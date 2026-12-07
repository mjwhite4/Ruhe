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
program test_perft

  use, intrinsic :: iso_fortran_env, only: int64
  use PerftCasesM, only: run_perft_cases_from_file
  use TestUtilsM, only: fail_msg
  implicit none

  character(len=:), allocatable :: setting
  integer :: status, value_length, ios
  logical :: run_all
  integer(int64) :: high_node_count

  ! Default selection.
  run_all = .false.
  high_node_count = 200000_int64

  ! Query the required string length first.
  call get_environment_variable( &
    "RUHE_PERFT_MAX_NODES", length=value_length, status=status)

  select case (status)
  case (1)
    ! Variable is absent: retain the default.

  case (0)
    if (value_length == 0) then
      call fail_msg("RUHE_PERFT_MAX_NODES is empty")
    end if

    allocate(character(len=value_length) :: setting)
    call get_environment_variable( &
      "RUHE_PERFT_MAX_NODES", value=setting, status=status)

    if (status /= 0) then
      call fail_msg("cannot read RUHE_PERFT_MAX_NODES")
    end if

    if (setting == "ALL") then
      run_all = .true.
    else
      if (verify(setting, "0123456789") /= 0) then
        call fail_msg("RUHE_PERFT_MAX_NODES must be positive digits or ALL")
      end if

      read(setting, *, iostat=ios) high_node_count
      if (ios /= 0) then
        call fail_msg("RUHE_PERFT_MAX_NODES exceeds the int64 range")
      end if
      if (high_node_count <= 0_int64) then
        call fail_msg("RUHE_PERFT_MAX_NODES must be positive")
      end if
    end if

  case default
    call fail_msg("cannot query RUHE_PERFT_MAX_NODES")
  end select


  ! FEN records, with additional node count fields: ";D1 44 ;D2 560 [...]"
  call run_perft_cases_from_file( &
          "./test/data/perft.epd", &
          node_limit=high_node_count, &
          run_all=run_all)

  ! EPD records including fields "hmcl", "fmvn", "D1", "D2", "D3", "D4", "D5", "D6", "id"
  call run_perft_cases_from_file( &
          path="./test/data/small_perft.epd", &
          node_limit=high_node_count, &
          run_all=run_all)

end program test_perft
