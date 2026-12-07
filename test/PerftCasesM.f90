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

  use, intrinsic :: iso_fortran_env, only: int64, iostat_end, iostat_eor
  use StringUtilsM, only: next_token, next_epd_operation, to_str
  use TestUtilsM, only: assert_perft, begin_suite, begin_test, pass_msg, fail_msg
  implicit none

  private

  public :: &
    check_perft_parser, &
    check_bounded_record_reader, &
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


  subroutine check_bounded_record_reader()

    integer :: unit, status
    character(len=4096) :: line
    character(len=:), allocatable :: message

    open(newunit=unit, status="scratch", form="formatted", &
      action="readwrite")

    write(unit, "(a)") repeat("x", 4095)
    write(unit, "(a)") repeat("x", 4096)
    write(unit, "(a)") repeat("x", 4097)
    rewind(unit)

    call read_bounded_record(unit, line, status, message)
    if (status /= 0) then
      call fail_msg("4095-character record rejected: "//message)
    end if
    if (line /= repeat("x", 4095)//" ") then
      call fail_msg("4095-character record read incorrectly")
    end if

    call read_bounded_record(unit, line, status, message)
    if (status /= 0) then
      call fail_msg("4096-character record rejected: "//message)
    end if
    if (line /= repeat("x", 4096)) then
      call fail_msg("4096-character record read incorrectly")
    end if

    call read_bounded_record(unit, line, status, message)
    if (status == 0) then
      call fail_msg("4097-character record accepted")
    end if
    if (index(message, "record exceeds") == 0) then
      call fail_msg("unexpected oversized-record diagnostic: "//message)
    end if

    close(unit=unit)

    ! empty record must succeed

    open(newunit=unit, status="scratch", form="formatted", &
      action="readwrite")

    write(unit, "(a)") ""
    rewind(unit)

    call read_bounded_record(unit, line, status, message)

    if (status /= 0) then
      call fail_msg("empty record read caused unexpected error: "//message)
    end if
    if (line /= "") then
      call fail_msg("empty record returned nonblank content")
    end if
    if (message /= "") then
      call fail_msg("empty record returned an unexpected diagnostic: "//message)
    end if

    close(unit=unit)

    ! 4097 spaces must be rejected

    open(newunit=unit, status="scratch", form="formatted", &
      action="readwrite")

    write(unit, "(a)") repeat(" ", 4097)
    rewind(unit)

    call read_bounded_record(unit, line, status, message)

    if (status == 0) then
      call fail_msg("record of 4097 spaces incorrectly accepted")
    end if
    if (index(message, "record exceeds") == 0) then
      call fail_msg("unexpected oversized-record diagnostic: "//message)
    end if

    close(unit=unit)

  end subroutine check_bounded_record_reader


  subroutine check_perft_parser()

    integer :: status
    character(len=:), allocatable :: message

    ! fen dialect (legacy)
    character(len=*), parameter :: epd1 = &
      '4k3/8/8/8/8/8/8/4K3 w - - 7 12 ;D1 5 ;D2 25'

    ! epd dialect
    character(len=*), parameter :: epd2 = &
      '4k3/8/8/8/8/8/8/4K3 w - - D1 5; D2 25; hmvc 7; fmvn 12; id "a;b";'

    character(len=*), parameter :: epd_hmvc = &
      '4k3/8/8/8/8/8/8/4K3 w - - 7 12 ; D1 5; hmvc 0; fmvn 12; id "conflicting hmvc";'
    character(len=*), parameter :: epd_fmvn = &
      '4k3/8/8/8/8/8/8/4K3 w - - 7 12 ; D1 5; hmvc 7; fmvn 11; id "conflicting fmvn";'
    character(len=*), parameter :: epd_empty = &
      '4k3/8/8/8/8/8/8/4K3 w - - 7 12 ; D1 5; hmvc 7; fmvn 12;; id "empty operation";'
    character(len=*), parameter :: epd_malformed = &
      '4k3/8/8/8/8/8/8/4K3 w - - 7 1. ; D1 5; hmvc 7; fmvn 12; id "malformed number";'

    ! reference values
    character(len=*), parameter :: ref_fen = &
      '4k3/8/8/8/8/8/8/4K3 w - - 7 12'
    integer, parameter :: ref_depths(2) = [1, 2]
    integer(int64), parameter :: ref_nodes(2) = [5_int64, 25_int64]

    type(PerftCaseT), dimension(:), allocatable :: &
            cases, cases1, cases2
    integer :: i

    allocate(cases(0), cases1(0), cases2(0))

    ! record_cases is usable only when status == 0

    call parse_perft_record(epd1, 1, cases1, status, message)
    if (status /= 0) then
      call fail_msg("valid legacy record rejected: "//message)
      return
    end if
    if (size(cases1) /= 2) then
      call fail_msg("expected two cases for epd1="//trim(epd1))
    end if

    call parse_perft_record(epd2, 2, cases2, status, message)
    if (status /= 0) then
      call fail_msg("valid EPD record rejected: "//message)
      return
    end if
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

    !--------------------------------------------------------------------------
    ! rejection of duplicate perft depth
    !--------------------------------------------------------------------------

    call parse_perft_record( &
      '4k3/8/8/8/8/8/8/4K3 w - - D1 5; D1 5;', &
      3, cases1, status, message)

    if (status == 0) then
      call fail_msg("duplicate perft depth was accepted")
    end if

    ! more rejections of unexpected handling

    if (index(message, "duplicate depth") == 0) then
      call fail_msg("unexpected duplicate-depth diagnostic: "//message)
    end if

    call parse_perft_record(epd_hmvc, 4, cases, status, message)
    if (status == 0) call fail_msg("conflicting hmvc was accepted")
    if (index(message, "conflicting halfmove clock") == 0) then
      call fail_msg("unexpected hmvc diagnostic: "//message)
    end if

    call parse_perft_record(epd_fmvn, 5, cases, status, message)
    if (status == 0) call fail_msg("conflicting fmvn was accepted")
    if (index(message, "conflicting fullmove number") == 0) then
      call fail_msg("unexpected fmvn diagnostic: "//message)
    end if

    call parse_perft_record(epd_empty, 6, cases, status, message)
    if (status == 0) call fail_msg("empty operation was accepted")
    if (index(message, "empty operation") == 0) then
      call fail_msg("unexpected empty-operation diagnostic: "//message)
    end if

    call parse_perft_record(epd_malformed, 7, cases, status, message)
    if (status == 0) call fail_msg("malformed fullmove number was accepted")
    if (index(message, "non-digits") == 0 .or. &
        index(message, "fullmove number") == 0) then
      call fail_msg("unexpected malformed-number diagnostic: "//message)
    end if

    ! partially accumulated cases

    call parse_perft_record( &
      '4k3/8/8/8/8/8/8/4K3 w - - D1 5; D1 5;', &
      7, cases, status, message)

    if (status == 0) call fail_msg("duplicate depth was accepted")
    if (index(message, "duplicate depth") == 0) then
      call fail_msg("unexpected duplicate-depth diagnostic: "//message)
    end if

    ! valid parse after rejected record

    ! A valid record after rejection must replace all previous outputs.
    call parse_perft_record(epd2, 8, cases, status, message)

    if (status /= 0) then
      call fail_msg("valid record rejected after previous failure: "//message)
      return
    end if

    if (message /= "") then
      call fail_msg("successful parse retained a diagnostic: "//message)
    end if

    if (size(cases) /= 2) then
      call fail_msg("successful parse retained or lost cases")
      return
    end if

    do i = 1, 2
      if (cases(i)%fen /= ref_fen) then
        call fail_msg("incorrect FEN after rejected record")
      end if

      if (cases(i)%depth /= ref_depths(i)) then
        call fail_msg("incorrect depth after rejected record")
      end if

      if (cases(i)%expected_nodes /= ref_nodes(i)) then
        call fail_msg("incorrect node count after rejected record")
      end if

      if (cases(i)%case_name /= "a;b") then
        call fail_msg("incorrect case name after rejected record")
      end if

      if (cases(i)%source_line /= 8) then
        call fail_msg("previous source line survived successful parse")
      end if
    end do


  end subroutine check_perft_parser


  ! @brief process all qualifying perft cases from file
  subroutine run_perft_cases_from_file(path, node_limit, run_all)

    character(len=*), intent(in) :: path
    integer(int64), intent(in) :: node_limit
    logical, intent(in) :: run_all

    integer :: parse_status
    character(len=:), allocatable :: parse_message

    type(PerftCaseT), dimension(:), allocatable :: cases

    call begin_suite("test_perft "//path)

    call read_perft_cases(path, cases, parse_status, parse_message)

    if (parse_status /= 0) then
      call fail_msg(parse_message)
      return
    end if

    call run_perft_cases(cases, node_limit, run_all)

  end subroutine run_perft_cases_from_file


  ! @brief open file, read complete records, skip comment lines, supply line numbers
  subroutine read_perft_cases(path, cases, parse_status, parse_message)

    character(len=*), intent(in) :: path
    type(PerftCaseT), dimension(:), allocatable, intent(out) :: cases
    integer, intent(out) :: parse_status
    character(len=:), allocatable, intent(out) :: parse_message

    type(PerftCaseT), dimension(:), allocatable :: record_cases
    character(len=:), allocatable :: read_message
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
    parse_status = 0
    parse_message = ""

    do
      call read_bounded_record(unit, line, ios, read_message)

      if (ios == iostat_end) exit

      source_line = source_line + 1

      if (ios /= 0) then
        parse_status = 1
        parse_message = trim(path)//": line "// &
          trim(to_str(source_line))//": "//read_message
        close(unit=unit)
        return
      end if

      line = adjustl(line)
      if (len_trim(line) == 0) cycle
      if (line(1:1) == "#") cycle

      call parse_perft_record(trim(line), source_line, record_cases, &
        parse_status, parse_message)

      if (parse_status /= 0) then
        call fail_msg(trim(path)//": "//parse_message)
        return
      end if
      cases = [cases, record_cases]
    end do

    close(unit=unit)
    if (size(cases) == 0) then
      parse_status = 1
      parse_message = "no perft cases found in "//trim(path)
    end if

  end subroutine read_perft_cases


  ! @brief validate FEN fields and D depth count operations, one case per operation, no search
  subroutine parse_perft_record(line, source_line, record_cases, status, message)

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
    type(PerftCaseT), allocatable, intent(out) :: record_cases(:)
    integer, intent(out) :: status
    character(len=:), allocatable, intent(out) :: message

    type(StateT) :: counter_limits
    integer :: depth, fmvn, hmvc, ifield, iop, itok, operations_start, &
      operation_status, separator_pos
    integer(int64) :: depth_value, expected_nodes, fmvn_value, hmvc_value
    character(len=:), allocatable :: case_name, fen, field, id
    type(StringT), allocatable :: fen_fields(:)
    logical :: at_end, is_fen_dialect, seen_fmvn, seen_hmvc, seen_id
    character(len=1) :: TAB = achar(9)

    type(EpdOperationT) :: epd_op
    type(EpdOperationT), allocatable :: epd_ops(:)

    status = 0
    message = ""
    allocate(record_cases(0))

    itok = 1
    is_fen_dialect = .false.
    seen_hmvc = .false.
    seen_fmvn = .false.
    seen_id = .false.
    fmvn = 1
    hmvc = 0
    id = ""
    allocate(fen_fields(0), epd_ops(0))

    ! parse four initial position fields, then fields five and six if the fifth is numeric
    do ifield=1,6
      call next_token(line, " ", itok, field)
      field = trim(adjustl(field))
      if (field == "") then
        status = 1
        message = "missing FEN at line "//trim(to_str(source_line))
        return
      end if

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
          "halfmove clock at line "//trim(to_str(source_line)), status, message)
        if (status /= 0) return
        seen_hmvc = .true.
        hmvc = int(hmvc_value)
      end if

      if (ifield == 6) then
        call parse_decimal_int64(field, fmvn_value, &
          1_int64, int(huge(counter_limits%fullmove_number), int64), &
          "fullmove number at line "//trim(to_str(source_line)), status, message)
        if (status /= 0) return
        seen_fmvn = .true.
        fmvn = int(fmvn_value)
      end if
    end do

    if (is_fen_dialect) then
      ! Skip whitespace before the optional legacy separator.
      do while (itok <= len_trim(line))
        if (line(itok:itok) /= " " .and. &
            line(itok:itok) /= TAB) exit
        itok = itok + 1
      end do

      if (itok <= len_trim(line)) then
        if (line(itok:itok) == ";") itok = itok + 1
      end if
    end if

    do
      call next_epd_operation(line, itok, field, at_end, operation_status)

      if (operation_status /= 0) then
        status = 1
        message = "invalid EPD operation at line "//trim(to_str(source_line))// &
          "; scanner status="//trim(to_str(operation_status))
        return
      end if

      if (at_end) exit

      if (len(field) == 0) then
        status = 1
        message = "empty operation at line "//trim(to_str(source_line))
        return
      end if

      separator_pos = scan(field, " "//TAB)

      if (separator_pos == 0) then
        status = 1
        message = "missing operation operand at line "//trim(to_str(source_line))// &
          "; operation=["//field//"]"
        return
      end if

      epd_op%opcode = field(:separator_pos - 1)
      epd_op%operand = trim(adjustl(field(separator_pos + 1:)))

      ! fetch hmvc
      if (epd_op%opcode == "hmvc") then
        call parse_decimal_int64(epd_op%operand, hmvc_value, &
          0_int64, int(huge(counter_limits%halfmove_clock), int64), &
          "halfmove clock at line "//trim(to_str(source_line)), status, message)
        if (status /= 0) return
        if (seen_hmvc) then
          if (hmvc_value /= int(hmvc, int64)) then
            status = 1
            message = "conflicting halfmove clock at line "// &
              trim(to_str(source_line))
            return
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
          "fullmove number at line "//trim(to_str(source_line)), status, message)
        if (status /= 0) return
        if (seen_fmvn) then
          if (fmvn_value /= int(fmvn, int64)) then
            status = 1
            message = "conflicting fullmove number at line "// &
              trim(to_str(source_line))
            return
          end if
        end if
        seen_fmvn = .true.
        fmvn = int(fmvn_value)
        cycle
      end if

      ! fetch id
      if (epd_op%opcode == "id") then
        if (seen_id) then
          status = 1
          message = "duplicate id"
          return
        end if
        epd_op%operand = trim(adjustl(epd_op%operand))

        if (len(epd_op%operand) < 2) then
          status = 1
          message = "invalid quoted id"
          return
        end if
        if (epd_op%operand(1:1) /= '"') then
          status = 1
          message = "invalid quoted id"
          return
        end if
        if (epd_op%operand(len(epd_op%operand):) /= '"') then
          status = 1
          message = "invalid quoted id"
          return
        end if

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
        status = 1
        message = "expected D<digits> at line "//trim(to_str(source_line))
        return
      end if

      if (epd_op%opcode(1:1) /= "D") then
        status = 1
        message = "unsupported opration ["//epd_op%opcode// &
          "] at line "//trim(to_str(source_line))
        return
      end if

      call parse_decimal_int64(epd_op%opcode(2:), depth_value, &
        1_int64, int(huge(depth), int64), &
        "perft depth at line "//trim(to_str(source_line)), status, message)
      if (status /= 0) return
      depth = int(depth_value)

      if (any(record_cases%depth == depth)) then
        status = 1
        message = "duplicate depth at line "//trim(to_str(source_line))
        return
      end if

      call parse_decimal_int64(epd_op%operand, expected_nodes, &
        0_int64, huge(0_int64), &
        "perft node count at line "//trim(to_str(source_line)), status, message)
      if (status /= 0) return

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
      status = 1
      message = "no depth/count cases at line "//trim(to_str(source_line))
    end if
  end subroutine  parse_perft_record


  ! @brief helper parse deimal integer, enforce inclusive bounds
  subroutine parse_decimal_int64(str, val, min_val, max_val, context, status, message)

    character(len=*), intent(in) :: str, context
    integer(int64), intent(out) :: val
    integer(int64), intent(in) :: min_val, max_val
    integer, intent(out) :: status
    character(len=:), allocatable, intent(out) :: message

    character(len=:), allocatable :: text
    integer :: ios

    status = 0
    message = ""
    val = 0_int64

    text = trim(adjustl(str))

    if (len(text) == 0) then
      status = 1
      message = "empty numeric value: "//context
      return
    end if

    !! require nonempty string to contain only decimal digits [0-9]
    if (verify(text, "0123456789") /= 0) then
      status = 1
      message = "non-digits in numeric value ["//text//"]: "//context
      return
    end if

    read(text, *, iostat=ios) val
    if (ios /= 0) then
      status = 1
      message = "numeric value exceeds int64 range ["//text//"]: "//context
      return
    end if

    if (val < min_val .or. val > max_val) then
      status = 1
      message = "numeric value ["//text//"] outside ["// &
        trim(to_str(min_val))//", "// &
        trim(to_str(max_val))//"]: "//context
      return
    end if

  end subroutine parse_decimal_int64


  !> Read one record, rejecting any longer than len(line).
  !! On overflow or I/O error, the caller must close the file.
  subroutine read_bounded_record(unit, line, status, message)

    integer, intent(in) :: unit
    character(len=*), intent(out) :: line
    integer, intent(out) :: status
    character(len=:), allocatable, intent(out) :: message

    character(len=len(line) + 1) :: buffer
    character(len=512) :: io_message
    integer :: ios, nchars

    line = ""
    message = ""
    nchars = 0

    read(unit, "(a)", advance="no", size=nchars, &
      iostat=ios, iomsg=io_message) buffer

    select case (ios)
    case (iostat_eor)
      ! The entire record fits, including the exact-capacity case.
      if (nchars > 0) line = buffer(:nchars)
      status = 0

    case (iostat_end)
      status = iostat_end

    case (0)
      ! Reading capacity + 1 characters proves the record is too long.
      status = 1
      message = "record exceeds "//trim(to_str(len(line)))//" characters"

    case default
      status = 1
      message = "record read failed: "//trim(io_message)
    end select

  end subroutine read_bounded_record


  ! @brief select cases and call assert_perft on each
  subroutine run_perft_cases(cases, node_limit, run_all)

    type(PerftCaseT), dimension(:), intent(in) :: cases
    integer(int64), intent(in) :: node_limit !! how many is too many to search
    logical, intent(in) :: run_all !! t/f search them anyway

    integer :: icase, npassed, nskipped
    character(len=*), parameter :: &
      YELLOW = achar(27)//"[33m", &
      RESET = achar(27)//"[0m"

    print "(a,i0,a)", "Parsed: ", size(cases), " cases"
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
    print "(a,i0,a,i0)", "Passed: ", npassed, "; Skipped: ", nskipped

  end subroutine run_perft_cases

end module PerftCasesM
