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

  use, intrinsic :: iso_fortran_env, only: int64, iostat_end
  use StringUtilsM, only: next_token, to_str
  use TestUtilsM, only: assert_perft, &
                        begin_suite, begin_test, pass_msg, fail_msg
  implicit none

  character(len=4096) :: epd_line
  character(len=:), allocatable :: fen, token
  integer, parameter :: PERFT_UNIT = 10
  integer :: depth, ios, irec, itok
  integer(int64) :: expected_nnodes

  call begin_suite("test_perft")

  open (unit=PERFT_UNIT, file="./test/data/perft.epd", status="old", iostat=ios)
  if (ios /= 0) &
    call fail_msg("failed to find/open perft.epd")

  ! track record number for error and information messages
  irec = 0
  do
    ! read whole line, handle EOF/ERR status
    read (unit=PERFT_UNIT, fmt="(a)", iostat=ios) epd_line
    irec = irec + 1
    if (ios == iostat_end) exit
    if (ios /= 0) call fail_msg("error reading perft.epd, irec="//to_str(irec))

    ! parse as fen, plus triples of "D", depth, and expected_nnodes
    itok = 1
    call next_token(epd_line, ";", itok, token)

    ! skip any blank lines
    if (token == "") cycle
    fen = trim(token)
    do
      call next_token(epd_line, ";", itok, token)
      token = trim(adjustl(token))
      if (token == "") exit
      if (token(1:1) /= "D") &
        error stop "expected D in perft.epd, irec="//to_str(irec)//": "//token
      read (unit=token(2:), fmt=*, iostat=ios) depth, expected_nnodes

      ! remove missing depth/expected_nnodes, ensure depth>0, and expected_nnodes>=0
      if (ios /= 0 .or. depth <= 0 .or. expected_nnodes < 0) &
        error stop "invalid depth/count in perft.epd, irec="//to_str(irec)
      ! TODO check for duplicate depths?
      ! TODO check for missing depths?
      ! TODO check for characters beyond the second integer?

      ! perform perft test at depth and compare expected_nnodes
      call assert_perft( &
        "perft.epd, irec="//to_str(irec), &
        fen, &
        depth, &
        expected_nnodes, &
        breakdown_opt=.false.)
    end do
  end do

  close (unit=PERFT_UNIT)

  ! Perft 1: Standard Starting Position
  call assert_perft( &
    "test_perft_startpos:", &
    "rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkq - 0 1", &
    4, 197281_int64, breakdown_opt=.false.)

  ! Perft 2: Kiwipete Position
  call assert_perft( &
    "test_perft_kiwipete:", &
    "r3k2r/p1ppqpb1/bn2pnp1/3PN3/1p2P3/2N2Q1p/PPPBBPPP/R3K2R w KQkq - 0 1", &
    4, 4085603_int64, breakdown_opt=.false.)

  ! Perft 3: Position 3 (Rook Attacks Castling Transit)
  call assert_perft( &
    "test_perft_rook_attack:", &
    "r3k2r/p1pp1pb1/bn2pnp1/3PN3/1p2P3/2N2Q1p/PPPBBPPP/R3K2R b KQkq - 0 1", &
    4, 3517436_int64, breakdown_opt=.false.)

  ! Perft 4: Position 4 (Promotions and Castling)
  call assert_perft( &
    "test_perft_pos4:", &
    "r3k2r/Pppp1ppp/1b3nbN/nP6/BBP1P3/q4N2/Pp1P2PP/R2Q1RK1 w kq - 0 1", &
    5, 15833292_int64, breakdown_opt=.false.)

  ! Perft 5: Position 5
  call assert_perft( &
    "test_perft_pos5:", &
    "rnbq1k1r/pp1Pbppp/2p5/8/2B5/8/PPP1NnPP/RNBQK2R w KQ - 1 8", &
    4, 2103487_int64, breakdown_opt=.false.)

  ! Perft 6: Position 6
  call assert_perft( &
    "test_perft_pos6:", &
    "r4rk1/1pp1qppp/p1np1n2/2b1p1B1/2B1P1b1/P1NP1N2/1PP1QPPP/R4RK1 w - - 0 1", &
    4, 3894594_int64, breakdown_opt=.false.)

  ! Perft 7: Simultaneous Check & Promotion
  call assert_perft( &
    "test_perft_simul_check:", &
    "n1n5/PPPk4/8/8/8/8/4Kppp/5N1N b - - 0 1", &
    5, 3605103_int64, breakdown_opt=.false.)

  ! Perft 8: Rook Captures / Castling Rights
  call assert_perft( &
    "test_perft_rook_cap:", &
    "r3k2r/8/8/8/8/8/8/R3K2R w KQkq - 0 1", &
    5, 7594526_int64, breakdown_opt=.false.)

  ! Perft 9: En Passant Discovered Check
  call assert_perft( &
    "test_perft_ep_disc:", &
    "8/8/8/k7/3pP2R/8/8/3K4 b - e3 0 1", &
    6, 1321438_int64, breakdown_opt=.false.)

  ! Perft 10: En Passant and Check
  call assert_perft( &
    "test_perft_ep_check:", &
    "8/2p5/3p4/KP5r/1R3p1k/8/4P1P1/8 w - - 0 1", &
    5, 674624_int64, breakdown_opt=.false.)

end program test_perft
