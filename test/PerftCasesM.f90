! ruhe — A UCI chess engine written in Fortran.
! Copyright (C) 2026 Michael White
!
! This program is free software: you can redistribute it and/or modify
! it under the terms of the GNU General Public License as published by
! the Free Software Foundation, either version 3 of the License, or
! (at your option) any later version.
!
! This program is distributed in the hope that it will be useful,
! but WITHOUT ANY WARRANTY; without even the implied warranty of
! MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
! GNU General Public License for more details.
!
! You should have received a copy of the GNU General Public License
! along with this program.  If not, see <https://www.gnu.org/licenses/>.
!-
module PerftCasesM

  use, intrinsic :: iso_fortran_env, only: int64, iostat_end
  use StringUtilsM, only: next_token, next_epd_operation, to_str
  use TestUtilsM, only: assert_perft, begin_suite, begin_test, pass_msg, fail_msg
  implicit none

  private

  public :: &
    check_perft_parser, &
    run_perft_cases_from_file

  type :: StringT
    character(len=:), allocatable :: text
  end type StringT

  type :: PerftCaseT
    character(len=:), allocatable :: case_name
    character(len=:), allocatable :: fen
    integer :: depth
    integer(int64) :: expected_nodes
    integer :: source_line
    logical :: breakdown=.false.
  end type PerftCaseT

  type :: EpdOperationT
    character(len=:), allocatable :: opcode
    character(len=:), allocatable :: operand
  end type EpdOperationT

contains

  subroutine check_perft_parser()

    ! fen dialect (legacy)
    character(len=*), parameter :: epd1 = &
      '4k3/8/8/8/8/8/8/4K3 w - - 7 12 ;D1 5 ;D2 25'

    ! epd dialect
    character(len=*), parameter :: epd2 = &
      '4k3/8/8/8/8/8/8/4K3 w - - D1 5; D2 25; hmvc 7; fmvn 12; id "a;b";'

    ! reference values
    character(len=*), parameter :: ref_fen = &
      '4k3/8/8/8/8/8/8/4K3 w - - 7 12'
    integer, parameter :: ref_depths(2) = [1, 2]
    integer(int64), parameter :: ref_nodes(2) = [5_int64, 25_int64]

    type(PerftCaseT), dimension(:), allocatable :: &
      cases1, cases2
    integer :: i

    allocate(cases1(0), cases2(0))

    call parse_perft_record(epd1, 1, cases1)
    if (size(cases1) /= 2) then
      call fail_msg("expected two cases for epd1="//trim(epd1))
    end if

    call parse_perft_record(epd2, 2, cases2)
    if (size(cases2) /= 2) then
      call fail_msg("expected two cases for epd2="//trim(epd2))
    end if

    do i = 1, 2

      if (cases1(i)%fen /= ref_fen .or. cases2(i)%fen /= ref_fen) then
        call fail_msg("parsed FEN does not match reference")
      end if

      if (cases1(i)%depth /= ref_depths(i) .or. &
          cases2(i)%depth /= ref_depths(i)) then
        call fail_msg("parsed depth does not match reference")
      end if

      if (cases1(i)%expected_nodes /= ref_nodes(i) .or. &
          cases2(i)%expected_nodes /= ref_nodes(i)) then
        call fail_msg("parsed nodes count does not match reference")
      end if

      if (cases2(i)%case_name /= "a;b") then
        call fail_msg("quoted ID containing semicolon was not preserved")
      end if
    end do

  end subroutine check_perft_parser


  ! @brief process all qualifying perft cases from file
  subroutine run_perft_cases_from_file(path, node_limit, run_all)

    character(len=*), intent(in) :: path
    integer(int64), intent(in) :: node_limit
    logical, intent(in) :: run_all

    type(PerftCaseT), dimension(:), allocatable :: cases

    call begin_suite("test_perft "//path)

    call read_perft_cases(path, cases)

    call run_perft_cases(cases, node_limit, run_all)

  end subroutine run_perft_cases_from_file


  ! @brief open file, read complete records, skip comment lines, supply line numbers
  subroutine read_perft_cases(path, cases)

    character(len=*), intent(in) :: path
    type(PerftCaseT), dimension(:), allocatable, intent(out) :: cases

    type(PerftCaseT), dimension(:), allocatable :: record_cases
    character(len=4096) :: line
    integer :: unit, ios, source_line
    character(len=512) :: message

    open (newunit=unit, file=path, status="old", action="read", &
      iostat=ios, iomsg=message)

    if (ios /= 0) then
      call fail_msg("cannot open "//trim(path)//": "//trim(message))
    end if

    ! track the source_line number for error and information messages
    source_line = 0
    allocate(cases(0))

    do
      ! read whole line, handle EOF/ERR status
      read (unit=unit, fmt="(a)", iostat=ios) line
      source_line = source_line + 1
      if (ios == iostat_end) exit
      if (ios /= 0) &
        call fail_msg("error reading: "//trim(path)//", source_line="// &
          trim(to_str(source_line)))

      line = adjustl(line)
      if (len_trim(line) == 0) cycle
      if (line(1:1) == "#") cycle

      call parse_perft_record(trim(line), source_line, record_cases)
      cases = [cases, record_cases]
    end do

    close(unit=unit)
    if (size(cases) == 0) &
      call fail_msg("no perft cases found in "//trim(path))

  end subroutine read_perft_cases


  ! @brief validate FEN fileds and D depth count operations, one case per operation, no search
  subroutine parse_perft_record(line, source_line, record_cases)

    ! Supported input:
    !   Four-field EPD with D<n>, hmvc, fmvn, and id operations.
    !   Legacy six-field FEN followed by perft operations.
    !
    ! Defaults:
    !   hmvc=0, fmvn=1.
    !
    ! Selection:
    !   Run when expected_nodes < node_limit, or when ALL is selected.

    use StateM, only: StateT

    character(len=*), intent(in) :: line
    integer, intent(in) :: source_line
    type(PerftCaseT), dimension(:), allocatable, intent(out) :: record_cases

    type(StateT) :: counter_limits
    integer :: depth, fmvn, hmvc, ifield, iop, itok, operations_start, &
      operation_status, separator_pos
    integer(int64) :: depth_value, expected_nodes, fmvn_value, hmvc_value
    character(len=:), allocatable :: case_name, fen, field, id
    type(StringT), allocatable :: fen_fields(:)
    logical :: at_end, is_fen_dialect, seen_fmvn, seen_hmvc, seen_id

    type(EpdOperationT) :: epd_op
    type(EpdOperationT), allocatable :: epd_ops(:)

    allocate(record_cases(0))
    allocate(fen_fields(0), epd_ops(0))

    itok = 1
    is_fen_dialect = .false.
    seen_hmvc = .false.
    seen_fmvn = .false.
    seen_id = .false.
    fmvn = 1
    hmvc = 0

    ! parse four initial position fields, then fields five and six if the fifth is numeric
    do ifield=1,6
      call next_token(line, " ", itok, field)
      field = trim(adjustl(field))
      if (field == "") &
        call fail_msg("missing FEN at line "//trim(to_str(source_line)))

      if (ifield <= 4) fen_fields = [fen_fields, StringT(field)]

      ! save position in case is_fen_dialect becomes .false.
      if (ifield == 4) then
        operations_start = itok
      end if

      ! if fifth field is non-numeric, reset scan position to operations_start
      if (ifield == 5) then
        if (verify(field, "0123456789") /= 0) then
          itok = operations_start
          exit
        end if
        is_fen_dialect = .true.
        call parse_decimal_int64(field, hmvc_value, &
          0_int64, int(huge(counter_limits%halfmove_clock), int64), &
          "halfmove clock at line "//trim(to_str(source_line)))
        seen_hmvc = .true.
        hmvc = int(hmvc_value)
      end if

      if (ifield == 6) then
        call parse_decimal_int64(field, fmvn_value, &
          1_int64, int(huge(counter_limits%fullmove_number), int64), &
          "fullmove number at line "//trim(to_str(source_line)))
        seen_fmvn = .true.
        fmvn = int(fmvn_value)
      end if
    end do

    if (is_fen_dialect) then
      ! Skip whitespace before the optional legacy separator.
      do while (itok <= len_trim(line))
        if (line(itok:itok) /= " " .and. &
            line(itok:itok) /= achar(9)) exit
        itok = itok + 1
      end do

      if (itok <= len_trim(line)) then
        if (line(itok:itok) == ";") itok = itok + 1
      end if
    end if

    id = ""
    do
      call next_epd_operation(line, itok, field, at_end, operation_status)

      if (operation_status /= 0) then
        call fail_msg( &
          "invalid EPD operation at line "//trim(to_str(source_line))// &
          "; scanner status="//trim(to_str(operation_status)))
        return
      end if

      if (at_end) exit

      if (len(field) == 0) then
        call fail_msg("empty operation at line "//trim(to_str(source_line)))
        return
      end if

      separator_pos = scan(field, " "//achar(9))

      if (separator_pos == 0) then
        call fail_msg( &
          "missing operation operand at line "//trim(to_str(source_line))// &
          "; operation=["//field//"]")
        return
      end if

      epd_op%opcode = field(:separator_pos - 1)
      epd_op%operand = trim(adjustl(field(separator_pos + 1:)))

      ! fetch hmvc
      if (epd_op%opcode == "hmvc") then
        call parse_decimal_int64(epd_op%operand, hmvc_value, &
          0_int64, int(huge(counter_limits%halfmove_clock), int64), &
          "halfmove clock at line "//trim(to_str(source_line)))
        if (seen_hmvc) then
          if (hmvc_value /= int(hmvc, int64)) then
            call fail_msg("conflicting halfmove clock at line "// &
              trim(to_str(source_line)))
          end if
        end if
        seen_hmvc = .true.
        hmvc = int(hmvc_value)
        cycle
      end if

      ! fetch fmvn
      if (epd_op%opcode == "fmvn") then
        call parse_decimal_int64(epd_op%operand, fmvn_value, &
          1_int64, int(huge(counter_limits%fullmove_number), int64), &
          "fullmove number at line "//trim(to_str(source_line)))
        if (seen_fmvn) then
          if (fmvn_value /= int(fmvn, int64)) then
            call fail_msg("conflicting fullmove number at line "// &
              trim(to_str(source_line)))
          end if
        end if
        seen_fmvn = .true.
        fmvn = int(fmvn_value)
        cycle
      end if

      ! fetch id
      if (epd_op%opcode == "id") then
        if (seen_id) call fail_msg("duplicate id")
        epd_op%operand = trim(adjustl(epd_op%operand))

        if (len(epd_op%operand) < 2) call fail_msg("invalid quoted id")
        if (epd_op%operand(1:1) /= '"') call fail_msg("invalid quoted id")
        if (epd_op%operand(len(epd_op%operand):) /= '"') call fail_msg("invalid quoted id")

        id = epd_op%operand(2:len(epd_op%operand)-1)
        seen_id = .true.
        cycle
      end if

      ! accumulate surviving operation keys, values
      epd_ops = [epd_ops, epd_op]
    end do

    fen = &
      fen_fields(1)%text//" "// &
      fen_fields(2)%text//" "// &
      fen_fields(3)%text//" "// &
      fen_fields(4)%text//" "// &
      trim(to_str(hmvc))//" "// &
      trim(to_str(fmvn))

    ! process "D<depth> <expected_nodes>"
    do iop=1, size(epd_ops)

      epd_op = epd_ops(iop)

      ! ensure depth key has leading "D"...
      if (len(epd_op%opcode) < 2) then
        call fail_msg("expected D<digits> at line "//trim(to_str(source_line)))
        return
      end if

      if (epd_op%opcode(1:1) /= "D") then
        call fail_msg("unsupported opration ["//epd_op%opcode// &
          "] at line "//trim(to_str(source_line)))
        return
      end if

      call parse_decimal_int64(epd_op%opcode(2:), depth_value, &
        1_int64, int(huge(depth), int64), &
        "perft depth at line "//trim(to_str(source_line)))
      depth = int(depth_value)

      if (any(record_cases%depth == depth)) then
        call fail_msg("duplicate depth at line "//trim(to_str(source_line)))
      end if

      call parse_decimal_int64(epd_op%operand, expected_nodes, &
        0_int64, huge(0_int64), &
        "perft node count at line "//trim(to_str(source_line)))

      if (len_trim(id) == 0) then
        case_name="EPD"// &
                " line "//trim(to_str(source_line))// &
                " depth "//trim(to_str(depth))
      else
        case_name = id
      end if

      record_cases = [record_cases, PerftCaseT( &
              case_name=case_name, fen=fen, depth=depth, &
                   expected_nodes=expected_nodes, source_line=source_line)]
    end do

    if (size(record_cases) == 0) then
      call fail_msg("no depth/count cases at line "//trim(to_str(source_line)))
    end if
  end subroutine  parse_perft_record


  ! @brief helper parse deimal integer, enforce inclusive bounds
  subroutine parse_decimal_int64(str, val, min_val, max_val, context)

    character(len=*), intent(in) :: str, context
    integer(int64), intent(out) :: val
    integer(int64), intent(in) :: min_val, max_val

    character(len=:), allocatable :: text
    integer :: ios

    text = trim(adjustl(str))

    if (len(text) == 0) then
      call fail_msg("empty numeric value: "//context)
      return
    end if

    !! require nonempty string to contain only decimal digits [0-9]
    if (verify(text, "0123456789") /= 0) then
      call fail_msg("non-digits in numeric value ["//text//"]: "//context)
      return
    end if

    read(text, *, iostat=ios) val
    if (ios /= 0) then
      call fail_msg("numeric value exceeds int64 range ["//text//"]: "//context)
      return
    end if

    if (val < min_val .or. val > max_val) then
      call fail_msg( &
        "numeric value ["//text//"] outside ["// &
        trim(to_str(min_val))//", "// &
        trim(to_str(max_val))//"]: "//context)
      return
    end if

  end subroutine parse_decimal_int64


  ! @brief select cases and call assert_perft on each
  subroutine run_perft_cases(cases, node_limit, run_all)

    type(PerftCaseT), dimension(:), intent(in) :: cases
    integer(int64), intent(in) :: node_limit !! how many is too many to search
    logical, intent(in) :: run_all !! t/f search them anyway

    integer :: icase, npassed, nskipped
    character(len=*), parameter :: &
      YELLOW = achar(27)//"[33m", &
      RESET = achar(27)//"[0m"

    print "(a,i0,a)", "Parsed: ", size(cases), "cases"
    npassed = 0
    nskipped = 0
    do icase = 1, size(cases)

      if (cases(icase)%expected_nodes >= node_limit .and. .not. run_all) then
        print "(a,a,a,i0,a,i0)", &
           "  "//YELLOW//"[SKIP]"//RESET//" ", cases(icase)%case_name, &
           " line ", cases(icase)%source_line, &
           " depth ", cases(icase)%depth
        nskipped = nskipped + 1
        cycle
      end if

      ! perform perft test at depth and compare expected_nnodes
      call assert_perft( &
        cases(icase)%case_name//", source_line="// &
          trim(to_str(cases(icase)%source_line)), &
        cases(icase)%fen, &
        cases(icase)%depth, &
        cases(icase)%expected_nodes, &
        cases(icase)%breakdown)
      npassed = npassed + 1
    end do
    print "(a,i0,a,i0)", "Passed: ", npassed, "; skipped: ", nskipped

  end subroutine run_perft_cases

end module PerftCasesM
