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
program test_perft_parser

  use PerftCasesM, only: check_bounded_record_reader, check_perft_parser
  use TestUtilsM, only: begin_suite, begin_test, pass_msg
  implicit none

  call begin_suite("test_perft_parser")

  call begin_test("EPD position and operation parser")
  call check_perft_parser()
  call pass_msg()

  call begin_test("bounded record reader")
  call check_bounded_record_reader()
  call pass_msg()

end program test_perft_parser
