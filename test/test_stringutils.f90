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
program test_stringutils

  use, intrinsic :: iso_fortran_env, only: int8, int16, int32, int64
  use TestUtilsM, only: begin_suite, begin_test, pass_msg, fail_msg
  use StringUtilsM
  implicit none

  character(len=:), allocatable :: operation
  integer :: cursor, scan_status
  logical :: at_end

  character(len=100) :: line
  character(len=:), allocatable :: token


  call begin_suite("test_stringutils")

  ! -------------------------------------------------------------------
  ! Case Conversion Functions (lower & upper)
  ! -------------------------------------------------------------------

  call begin_test("lower conversion")
  if (trim(to_lower("e2e4 e7e8q KQkq 123!")) /= "e2e4 e7e8q kqkq 123!") then
    call fail_msg("lowercase conversion string mismatch")
  end if
  call pass_msg()

  call begin_test("upper conversion")
  if (trim(to_upper("e2e4 e7e8q KQkq 123!")) /= "E2E4 E7E8Q KQKQ 123!") then
    call fail_msg("uppercase conversion string mismatch")
  end if
  call pass_msg()

  ! -------------------------------------------------------------------
  ! Token Parsing (next_token)
  ! -------------------------------------------------------------------

  call begin_test("next_token parsing")
  line = "position startpos moves e2e4"
  cursor = 1

  call next_token(line, " ", cursor, token)
  if (token /= "position") call fail_msg("token 1 mismatch")

  call next_token(line, " ", cursor, token)
  if (token /= "startpos") call fail_msg("token 2 mismatch")

  call next_token(line, " ", cursor, token)
  if (token /= "moves") call fail_msg("token 3 mismatch")

  call next_token(line, " ", cursor, token)
  if (token /= "e2e4") call fail_msg("token 4 mismatch")

  call next_token(line, " ", cursor, token)
  if (len_trim(token) /= 0) then
    call fail_msg("expected empty token flag at end of line")
  end if
  call pass_msg()

  ! -------------------------------------------------------------------
  ! Integer Formatting (hexstr, octstr, intstr)
  ! -------------------------------------------------------------------

  call begin_test("hexstr formatting")
  if (trim(to_hex(-1_int8)) /= "0xFF" .or. &
      trim(to_hex(255_int16)) /= "0x00FF" .or. &
      trim(to_hex(255_int32)) /= "0x000000FF" .or. &
      trim(to_hex(255_int64)) /= "0x00000000000000FF") then
    call fail_msg("hexadecimal string formatting mismatch")
  end if
  call pass_msg()

  call begin_test("octstr formatting")
  if (trim(to_oct(63_int8)) /= "0o077" .or. &
      trim(to_oct(63_int16)) /= "0o000077" .or. &
      trim(to_oct(63_int32)) /= "0o00000000077" .or. &
      trim(to_oct(63_int64)) /= "0o0000000000000000000077") then
    call fail_msg("octal string formatting mismatch")
  end if
  call pass_msg()

  call begin_test("intstr formatting")
  if (trim(to_str(127_int8)) /= "127" .or. &
      trim(to_str(32767_int16)) /= "32767" .or. &
      trim(to_str(2147483647_int32)) /= "2147483647" .or. &
      trim(to_str(9223372036854775807_int64)) /= "9223372036854775807") then
    call fail_msg("integer string formatting mismatch")
  end if
  call pass_msg()

  ! -------------------------------------------------------------------
  ! EPD scanner: quoted semicolon
  ! -------------------------------------------------------------------

  call begin_test("EPD scanner: quoted semicolon")

  cursor = 1
  call next_epd_operation('id "a;b";', cursor, operation, at_end, scan_status)

  if (scan_status /= 0 .or. at_end) then
    call fail_msg("failed to read quoted operation")
  end if
  if (operation /= 'id "a;b"') then
    call fail_msg("semicolon inside quoted string split the operation")
  end if

  call next_epd_operation('id "a;b";', cursor, operation, at_end, scan_status)
  if (scan_status /= 0 .or. .not. at_end) then
    call fail_msg("expected end of record after terminating semicolon")
  end if

  call pass_msg()

  ! -------------------------------------------------------------------
  ! EPD scanner: repeated semicolons
  ! -------------------------------------------------------------------

  call begin_test("EPD scanner: repeated semicolons")

  cursor = 1
  call next_epd_operation(';;', cursor, operation, at_end, scan_status)
  if (scan_status /= 0 .or. at_end .or. operation /= "") then
    call fail_msg("first semicolon must produce an empty operation")
  end if
  if (cursor /= 2) call fail_msg("first semicolon was not consumed")

  call next_epd_operation(';;', cursor, operation, at_end, scan_status)
  if (scan_status /= 0 .or. at_end .or. operation /= "") then
    call fail_msg("second semicolon must produce another empty operation")
  end if
  if (cursor /= 3) call fail_msg("second semicolon was not consumed")

  call next_epd_operation(';;', cursor, operation, at_end, scan_status)
  if (scan_status /= 0 .or. .not. at_end) then
    call fail_msg("expected end of record after both semicolons")
  end if

  call pass_msg()

  ! -------------------------------------------------------------------
  ! EPD scanner: unterminated quoted string
  ! -------------------------------------------------------------------

  call begin_test("EPD scanner: unterminated quoted string")

  cursor = 1
  call next_epd_operation('id "unfinished;', cursor, operation, at_end, scan_status)

  if (scan_status /= 2) then
    call fail_msg("unterminated quoted string was not diagnosed")
  end if
  if (at_end) then
    call fail_msg("malformed operation incorrectly reported normal end of record")
  end if
  if (operation /= "") then
    call fail_msg("malformed operation returned a partial token")
  end if

  call pass_msg()

end program test_stringutils
