#!/usr/bin/env python3
"""Cumulative UCI smoke tests; standard library only (Linux and macOS).

Usage: python3 test/test_uci.py ./ruhe-debug [--verbose] [--timeout 10]
Each case owns a fresh process. Search move legality remains the responsibility
of the internal tests and the separate integration suite.
"""
import argparse
import os
from pathlib import Path
import queue
import re
import select
import subprocess
import sys
import threading
import time

GREEN = "\033[32m"
RED = "\033[31m"
RESET = "\033[0m"

class Engine:
    def __init__(self, path, timeout=10.0, verbose=False, extra_args=()):
        self.timeout = timeout
        self.verbose = verbose
        self.responses = queue.Queue()
        self.lines = []
        self.expected = []
        env = os.environ.copy()
        env['GFORTRAN_UNBUFFERED_PRECONNECTED'] = 'y'
        self.process = subprocess.Popen(
            [path, *extra_args], stdin=subprocess.PIPE, stdout=subprocess.PIPE,
            stderr=None, text=True, encoding='utf-8', errors='replace',
            bufsize=1, env=env)
        self.reader = threading.Thread(target=self._read, daemon=True)
        self.reader.start()

    def close_input_and_wait(self, allow_bestmove=False):
        """Require clean exit within timeout after closing engine stdin."""
        started = time.monotonic()
        deadline = started + self.timeout

        self.process.stdin.close()

        try:
            status = self.process.wait(
                timeout=max(0.001, deadline - time.monotonic())
            )
        except subprocess.TimeoutExpired:
            raise RuntimeError("engine did not exit after stdin EOF")

        self.reader.join(
            timeout=max(0.0, deadline - time.monotonic())
        )
        if self.reader.is_alive():
            raise RuntimeError("stdout did not close after stdin EOF")
        if status != 0:
            raise RuntimeError(f"EOF shutdown returned status {status}")

        # All output is now collected. Preserve strict duplicate detection.
        actual = [
            line.strip() for line in self.lines
            if self._is_reply(line.strip())
        ]
        if actual[:len(self.expected)] != self.expected:
            raise RuntimeError("protocol reply mismatch before EOF")

        extra = actual[len(self.expected):]
        if extra:
            if not allow_bestmove or len(extra) != 1:
                raise RuntimeError(f"unexpected replies after EOF: {extra!r}")
            if not re.fullmatch(
                r"bestmove [a-h][1-8][a-h][1-8][qrbn]?"
                r"(?: ponder [a-h][1-8][a-h][1-8][qrbn]?)?",
                extra[0],
            ):
                raise RuntimeError(f"invalid final bestmove: {extra[0]!r}")
            self.expected.extend(extra)

        if self.verbose:
            print(f"  EOF shutdown: {time.monotonic() - started:.3f}s")

    def _read(self):
        try:
            for line in self.process.stdout:
                line = line.rstrip('\r\n')
                self.lines.append(line)
                self.responses.put(line)
        finally:
            self.responses.put(None)

    def __enter__(self):
        return self

    def __exit__(self, kind, value, traceback):
        try:
            if kind is None:

                # prevent sending quit after eof test closed stdin
                if not self.process.stdin.closed:
                    self.send('quit')
                try:
                    status = self.process.wait(timeout=self.timeout)
                except subprocess.TimeoutExpired:
                    raise RuntimeError('engine did not exit after quit')
                self.reader.join(timeout=self.timeout)
                if self.reader.is_alive():
                    raise RuntimeError('stdout reader did not reach EOF')
                if status != 0:
                    raise RuntimeError(f'engine exited with status {status}')
                actual = [line.strip() for line in self.lines
                          if self._is_reply(line.strip())]
                if actual != self.expected:
                    raise RuntimeError(f'extra/missing protocol replies: expected '
                                       f'{self.expected!r}, received {actual!r}')
        finally:
            if self.process.poll() is None:
                self.process.terminate()
                try:
                    self.process.wait(timeout=2)
                except subprocess.TimeoutExpired:
                    self.process.kill()
                    self.process.wait(timeout=2)
            self.reader.join(timeout=2)
            self.process.stdin.close()
            if not self.reader.is_alive():
                self.process.stdout.close()
        return False

    @staticmethod
    def _is_reply(line):
        return line in ('uciok', 'readyok') or line.split()[:1] == ['bestmove']

    def write(self, text):
        if self.verbose:
            print(f'  --> {text!r}')
        self.process.stdin.write(text)
        self.process.stdin.flush()

    def write_bounded(self, text):
        """Write ASCII test payloads with a deadline (POSIX pipes).

        No other writer may use stdin concurrently. Existing writes are flushed.
        Nonblocking os.write avoids a blocked Python writer during cleanup.
        """
        data = text.encode("ascii")
        if self.verbose:
            print(f"  --> bounded write: {len(data)} bytes")
        fd = self.process.stdin.fileno()
        was_blocking = os.get_blocking(fd)
        deadline = time.monotonic() + self.timeout
        offset = 0
        os.set_blocking(fd, False)
        try:
            while offset < len(data):
                remaining = deadline - time.monotonic()
                if remaining <= 0:
                    raise RuntimeError("timeout writing overflow test input")
                try:
                    _, writable, _ = select.select([], [fd], [], remaining)
                    if not writable:
                        raise RuntimeError("timeout writing overflow test input")
                    count = os.write(fd, data[offset:offset + 4096])
                except (BlockingIOError, InterruptedError):
                    continue
                if count == 0:
                    raise RuntimeError("zero-byte write to engine stdin")
                offset += count
        finally:
            os.set_blocking(fd, was_blocking)

    def expect_overflow(self):
        diagnostic = "info string rejected command; input line too long"
        deadline = time.monotonic() + self.timeout
        while True:
            remaining = deadline - time.monotonic()
            if remaining <= 0:
                raise RuntimeError("timeout waiting for overflow rejection")
            try:
                line = self.responses.get(timeout=remaining)
            except queue.Empty:
                raise RuntimeError("timeout waiting for overflow rejection")
            if line is None:
                raise RuntimeError("EOF while waiting for overflow rejection")
            line = line.strip()
            if self.verbose:
                print(f"  <-- {line}")
            if line == diagnostic:
                return
            if self._is_reply(line):
                raise RuntimeError(f"expected overflow rejection, received {line!r}")

    def send(self, command):
        self.write(command + '\n')

    def expect(self, wanted, deadline=None):
        if deadline is None:
            deadline = time.monotonic() + self.timeout
        while True:
            remaining = deadline - time.monotonic()
            if remaining <= 0:
                raise RuntimeError(f'timeout waiting for {wanted}')
            try:
                line = self.responses.get(timeout=remaining)
            except queue.Empty:
                raise RuntimeError(f'timeout waiting for {wanted}')
            if line is None:
                raise RuntimeError(f'EOF while waiting for {wanted}')
            line = line.strip()
            if self.verbose:
                print(f'  <-- {line}')
            if wanted.startswith("info string "):
                if line == wanted or line.startswith(wanted + " "):
                    return line
            if not self._is_reply(line):
                continue  # Identification, info, and diagnostic lines.
            matches = (line.startswith('bestmove ') if wanted == 'bestmove'
                       else line == wanted)
            if not matches:
                raise RuntimeError(f'expected {wanted}, received {line!r}')
            self.expected.append(line)
            return line

    def expect_rejection(self):
        deadline = time.monotonic() + self.timeout

        while True:
            remaining = deadline - time.monotonic()
            if remaining <= 0:
                raise RuntimeError("timeout waiting for go rejection")

            try:
                line = self.responses.get(timeout=remaining)
            except queue.Empty:
                raise RuntimeError("timeout waiting for go rejection")

            if line is None:
                raise RuntimeError("EOF while waiting for go rejection")

            line = line.strip()
            if self.verbose:
                print(f"  <-- {line}")

            if line.startswith("info string rejected go command;"):
                return

            if self._is_reply(line):
                raise RuntimeError(
                    f"expected go rejection before protocol reply: {line!r}"
                )

    def handshake(self):
        self.send('uci')
        self.expect('uciok')
        self.send('isready')
        self.expect('readyok')

    def no_reply(self, duration):
        """Observe a bounded window before completing a fragmented command."""
        deadline = time.monotonic() + duration
        while True:
            remaining = deadline - time.monotonic()
            if remaining <= 0:
                return
            try:
                line = self.responses.get(timeout=remaining)
            except queue.Empty:
                return
            if line is None:
                raise RuntimeError('EOF before fragmented command was completed')
            if self.verbose:
                print(f'  <-- {line}')
            if self._is_reply(line.strip()):
                raise RuntimeError(f'protocol reply before newline: {line!r}')


def read_ruhe_state(engine):
    engine.send("ruhe_state")
    snapshot = []

    for field in ("fen", "history_count", "history", "threefold", "end"):
        prefix = f"info string ruhe_state {field}"
        line = engine.expect(prefix).strip()

        if field == "end":
            if line != prefix:
                raise RuntimeError(f"invalid snapshot terminator: {line!r}")
        elif not line.startswith(prefix + " "):
            raise RuntimeError(f"invalid snapshot field: {line!r}")

        snapshot.append(line)

    return tuple(snapshot)


def test_basic_handshake(engine_path, **options):
    with Engine(engine_path, **options) as engine:
        engine.handshake()


def test_batched_commands(engine_path, **options):
    with Engine(engine_path, **options) as engine:
        engine.write('uci\nisready\nisready\n')
        deadline = time.monotonic() + engine.timeout
        for reply in ('uciok', 'readyok', 'readyok'):
            engine.expect(reply, deadline)


def test_combined_search_limits(engine_path, **options):
    with Engine(engine_path, **options) as engine:
        engine.handshake()
        engine.send("position startpos")
        engine.send("go depth 20 nodes 1")
        reply = engine.expect("bestmove")

        if not re.fullmatch(
                r"bestmove [a-h][1-8][a-h][1-8][qrbn]?"
                r"(?: ponder [a-h][1-8][a-h][1-8][qrbn]?)?",
                reply,):
            raise RuntimeError(f"invalid fallback bestmove: {reply!r}")

        # A fresh search must clear the previous interruption and budget.
        engine.send("isready")
        engine.expect("readyok")

        # record the output position
        start = len(engine.lines)

        engine.send("go depth 3")
        reply = engine.expect("bestmove")

        if not re.fullmatch(
                r"bestmove [a-h][1-8][a-h][1-8][qrbn]?"
                r"(?: ponder [a-h][1-8][a-h][1-8][qrbn]?)?",
                reply,):
            raise RuntimeError(f"invalid bestmove after limited search: {reply!r}")

        # prove that depth 3 completes, by examining info depth outputs
        completed_depths = []

        for line in engine.lines[start:]:
            match = re.match(r"^info depth (\d+)(?:\s|$)", line.strip())
            if match:
                completed_depths.append(int(match.group(1)))

        if 3 not in completed_depths:
            raise RuntimeError(
                "search after node exhaustion did not report completed depth 3"
            )


def test_combined_limits_depth_first(engine_path, **options):
    with Engine(engine_path, **options) as engine:
        engine.handshake()
        engine.send("position startpos")

        start = len(engine.lines)
        engine.send("go depth 2 nodes 1000000")
        reply = engine.expect("bestmove")

        if not re.fullmatch(
                r"bestmove [a-h][1-8][a-h][1-8][qrbn]?"
                r"(?: ponder [a-h][1-8][a-h][1-8][qrbn]?)?",
                reply,):
            raise RuntimeError(f"invalid bestmove: {reply!r}")

        depths = []
        for line in engine.lines[start:]:
            match = re.match(r"^info depth (\d+)(?:\s|$)", line.strip())
            if match:
                depths.append(int(match.group(1)))

        if not depths or max(depths) != 2:
            raise RuntimeError(f"expected completed depth 2, received depths {depths!r}")



def test_fragmented_command(engine_path, **options):
    with Engine(engine_path, **options) as engine:
        engine.handshake()
        engine.write('isrea')
        engine.no_reply(0.2)
        engine.write('dy\n')
        engine.expect('readyok')
        # Confirm continued operation after reconstructing the command.
        engine.send('isready')
        engine.expect('readyok')


def test_crlf_input(engine_path, **options):
    with Engine(engine_path, **options) as engine:
        engine.write('uci\r\nisready\r\n')
        engine.expect('uciok')
        engine.expect('readyok')


def test_eof_idle(engine_path, **options):
    with Engine(engine_path, **options) as engine:
        engine.handshake()
        engine.close_input_and_wait()


def test_eof_during_search(engine_path, **options):
    with Engine(engine_path, **options) as engine:
        engine.handshake()
        engine.send("position startpos")

        # go inifinite avoids the search completing naturally before eof.
        engine.send("go infinite")

        # readiness confirms that the engine is responding before close
        engine.send("isready")
        engine.expect("readyok")

        # allow zero or one final best move satisfies shutdown or move reply
        engine.close_input_and_wait(allow_bestmove=True)


def test_history_capacity(engine_path, **options):
    # 1000 history replies minus 99 reserved for search.; the initial position occupies ply 1.
    max_history = 901
    cycle = ["g1f3", "g8f6", "f3g1", "f6g8"]
    moves = (cycle * ((max_history + 4) // 4))[:max_history + 1]

    with Engine(engine_path, **options) as engine:
        engine.handshake()

        engine.send(
            "position startpos moves " + " ".join(moves[:max_history])
        )
        engine.send("isready")
        engine.expect("readyok")
        saved = read_ruhe_state(engine)

        count = int(saved[1].split(maxsplit=4)[4])
        actual_moves = saved[2].split()[4:]
        if count != max_history or actual_moves != moves[:max_history]:
            raise RuntimeError(
                f"incorrect history at capacity: {saved!r}"
            )

        # One extra move must reject the whole replacement.
        engine.send("position startpos moves " + " ".join(moves))
        engine.expect(
            "info string rejected position command; "
            "move history exceeds supported capacity"
        )
        engine.send("isready")
        engine.expect("readyok")

        if read_ruhe_state(engine) != saved:
            raise RuntimeError("capacity rejection changed position or history")

        # Verify recovery with a distinct, predictable search result.
        engine.send("position fen r7/1P6/8/8/8/8/2k5/K7 w - - 0 1")
        engine.send("isready")
        engine.expect("readyok")
        engine.send("go depth 3")

        reply = engine.expect("bestmove")
        if not re.fullmatch(
            r"bestmove b7a8[qrbn]"
            r"(?: ponder [a-h][1-8][a-h][1-8][qrbn]?)?",
            reply.strip(),
        ):
            raise RuntimeError(
                f"invalid promotion after capacity rejection: {reply!r}"
            )


def test_position_and_search(engine_path, **options):
    with Engine(engine_path, **options) as engine:
        engine.handshake()
        engine.send('ucinewgame')
        engine.send('isready')
        engine.expect('readyok')
        engine.send('position startpos moves e2e4 e7e5')
        engine.send('isready')
        engine.expect('readyok')
        engine.send('go depth 3')
        reply = engine.expect('bestmove')
        if not re.fullmatch(r'bestmove [a-h][1-8][a-h][1-8][qrbn]?'
                            r'(?: ponder [a-h][1-8][a-h][1-8][qrbn]?)?', reply):
            raise RuntimeError(f'invalid bestmove syntax for nonterminal root: {reply!r}')


def test_repetition_and_history(engine_path, **options):
    history_position = (
      "position startpos moves "
      "g1f3 g8f6 f3g1 f6g8 g1f3 g8f6 f3g1 f6g8"
      )
    fen_position = (
      "position fen "
      "rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR "
      "w KQkq - 8 5"
    )

    with Engine(engine_path, **options) as engine:

        engine.handshake()
        engine.send('ucinewgame')
        engine.send('isready')
        engine.expect('readyok')

        for position, expect_repetition in (
            (history_position, True),
            (fen_position, False),
            (history_position, True),
            ):

            engine.send(position)
            engine.send('isready')
            engine.expect('readyok')

            engine.send('go depth 1')
            reply = engine.expect('bestmove')

            if expect_repetition:
                if reply.strip() != "bestmove 0000":
                    raise RuntimeError(f"expected repetition draw response, received {reply!r}")

            elif not re.fullmatch(
                    r'bestmove [a-h][1-8][a-h][1-8][qrbn]?'
                    r'(?: ponder [a-h][1-8][a-h][1-8][qrbn]?)?',
                    reply.strip(),
                    ):
                raise RuntimeError(f'invalid bestmove syntax for nonterminal root: {reply!r}')

def test_counter_overflow(engine_path, **options):
    cases = (
        # Halfmove clock reaches its maximum.
        ("4k3/8/8/8/8/8/8/4K3 w - - 32766 1", "e1f1",
         "4k3/8/8/8/8/8/8/5K2 b - - 32767 1"),

        # Halfmove clock saturates.
        ("4k3/8/8/8/8/8/8/4K3 b - - 32767 1", "e8f8",
         "5k2/8/8/8/8/8/8/4K3 w - - 32767 2"),

        # Capture resets the halfmove clock even at its maximum.
        ("4k3/8/8/8/8/8/8/4Kq2 w - - 32767 1", "e1f1",
         "4k3/8/8/8/8/8/8/5K2 b - - 0 1"),

        # Black's move increments the fullmove number to its maximum.
        ("4k3/8/8/8/8/8/8/4K3 b - - 0 32766", "e8f8",
         "5k2/8/8/8/8/8/8/4K3 w - - 1 32767"),

        # Black's move saturates the fullmove number.
        ("4k3/8/8/8/8/8/8/4K3 b - - 0 32767", "e8f8",
         "5k2/8/8/8/8/8/8/4K3 w - - 1 32767"),

        # White's move leaves the fullmove number unchanged, resets halfmove.
        ("4k3/8/8/8/8/8/4P3/4K3 w - - 32767 32767", "e2e4",
         "4k3/8/8/8/4P3/8/8/4K3 b - e3 0 32767"),
    )

    with Engine(engine_path, **options) as engine:
        engine.handshake()

        for pos1, move, pos2 in cases:
            engine.send(f"position fen {pos1} moves {move}")
            engine.send("isready")
            engine.expect("readyok")

            snapshot = read_ruhe_state(engine)
            expected_fen = f"info string ruhe_state fen {pos2}"

            if snapshot[0] != expected_fen:
                raise RuntimeError(
                    f"incorrect counters after {move} from {pos1!r}: "
                    f"expected {expected_fen!r}, received {snapshot[0]!r}"
                )

            count = int(snapshot[1].split(maxsplit=4)[4])
            saved_moves = snapshot[2].split()[4:]
            if count != 1 or saved_moves != [move]:
                raise RuntimeError(
                    f"move was not installed correctly: {snapshot!r}"
                )


def test_search_preserves_long_history(engine_path, **options):
    cycle = ["g1f3", "g8f6", "f3g1", "f6g8"]
    moves = cycle * 25 + ["e2e4"] # 100 knight ply, plus one pawn ply

    with Engine(engine_path, **options) as engine:
        engine.handshake()

        engine.send("position startpos moves " + " ".join(moves))
        engine.send("isready")
        engine.expect("readyok")

        saved = read_ruhe_state(engine)

        # Each line has four prefix words, followed by its value.
        saved_count = int(saved[1].split(maxsplit=4)[4])
        saved_moves = saved[2].split()[4:]
        saved_nlines = len(engine.lines)

        if saved_count != 101:
            raise RuntimeError(
                f"unexpected saved history: count={saved_count}, moves={saved_moves!r}"
            )

        engine.send("go depth 3")
        reply = engine.expect("bestmove")

        if not re.fullmatch(
            r"bestmove [a-h][1-8][a-h][1-8][qrbn]?"
            r"(?: ponder [a-h][1-8][a-h][1-8][qrbn]?)?",
            reply.strip(),
        ):
            raise RuntimeError(f"invalid long-history bestmove: {reply!r}")

        actual = read_ruhe_state(engine)

        if actual != saved:
            raise RuntimeError("search changed the root position or history")

        if not any(
            re.match(r"^info depth 3(?:\s|$)", line.strip())
            for line in engine.lines[saved_nlines:]
        ):
            raise RuntimeError(
                "long-history search did not complete depth 3"
            )


def test_unknown_command_recovery(engine_path, **options):
    with Engine(engine_path, **options) as engine:
        engine.handshake()

        engine.send("ruhe_unknown_command")
        engine.send("isready")
        engine.expect("readyok")

        engine.send("position startpos")
        engine.send("go depth 3")
        reply = engine.expect("bestmove")

        if not re.fullmatch(
                r"bestmove [a-h][1-8][a-h][1-8][qrbn]?"
                r"(?: ponder [a-h][1-8][a-h][1-8][qrbn]?)?",
                reply,):
            raise RuntimeError(f"invalid bestmove after unknown command: {reply!r}")


def test_rejected_go_recovery(engine_path, **options):
    with Engine(engine_path, **options) as engine:
        engine.handshake()
        engine.send("position startpos")

        for command in (
                "go depth 20 nodes 0", 
                "go ruhe_unknown_parameter",
                "go depth", 
                "go nodes", 
                "go depth abc", 
                "go nodes abc", 
                ):
            engine.send(command)
            engine.send("isready")
            engine.expect_rejection()
            engine.expect("readyok")

        # record the output position
        start = len(engine.lines)

        engine.send("go depth 3")
        reply = engine.expect("bestmove")

        if not re.fullmatch(
                r"bestmove [a-h][1-8][a-h][1-8][qrbn]?"
                r"(?: ponder [a-h][1-8][a-h][1-8][qrbn]?)?",
                reply,):
            raise RuntimeError(f"invalid bestmove after rejected go commands: {reply!r}")

        # prove that depth 3 completes, by examining info depth outputs
        completed_depths = []

        for line in engine.lines[start:]:
            match = re.match(r"^info depth (\d+)(?:\s|$)", line.strip())
            if match:
                completed_depths.append(int(match.group(1)))

        if 3 not in completed_depths:
            raise RuntimeError(
                "search after rejected go commands did not report completed depth 3")


def test_rejected_position_recovery(engine_path, **options):
    with Engine(engine_path, **options) as engine:
        engine.handshake()

        # preserve this valid position, move history
        engine.send("position startpos moves e2e4 e7e5")
        first_state = read_ruhe_state(engine)

        # Each line has four prefix words, followed by its value.
        count = int(first_state[1].split(maxsplit=4)[4])
        moves = first_state[2].split()[4:]

        if count != 2 or moves != ["e2e4", "e7e5"]:
            raise RuntimeError(
                f"unexpected saved history: count={count}, moves={moves!r}"
            )

        # after invalid fen, verify no change to valid position and move history
        for command in (
            "position fen invalid",
            "position fen invalid w - - 0 1"):
            engine.send(command)
            engine.expect("info string rejected position command;")
            engine.send("isready")
            engine.expect("readyok")

            actual = read_ruhe_state(engine)
            if actual != first_state:
                raise RuntimeError(
                    f"position or history changed after {command!r}:"
                    f"{actual!r}"
                )

        # after position with one invalid move, e2e5, verify no change
        engine.send("position startpos moves d2d4 d7d5 e2e5")
        engine.expect("info string rejected position command;")
        engine.send("isready")
        engine.expect("readyok")
        actual = read_ruhe_state(engine)
        if actual != first_state:
             raise RuntimeError(
                 f"position or history changed after rejection: {actual!r}"
             )

        # variety of invalid hmvc fmvn values
        for send_hf in (
            " abc 1", # invalid halfmove nonnumeric
            " 0 abc", # invalid fullmove nonnumeric
            " -1 1", # invalid halfmove negative
            " 0 0", # invalid fullmove zero
            " 999999999999999999999999 1", # invalid halfmove overflow
            " 0 999999999999999999999999", # invalid fullmove overflow
            ):
            send_fen = "position fen rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkq -"+send_hf
            engine.send(send_fen)
            engine.expect("info string rejected position command;")
            engine.send("isready")
            engine.expect("readyok")

            actual = read_ruhe_state(engine)
            if actual != first_state:
                raise RuntimeError(
                    f"position or history changed after fen rejection: {actual!r}"
                )

        # final valid position and search
        engine.send("position startpos moves e2e4 e7e5 d2d4")
        engine.send("isready")
        engine.expect("readyok")

        engine.send("go depth 3")
        actual = engine.expect("bestmove")
        if not re.fullmatch(
                r"bestmove [a-h][1-8][a-h][1-8][qrbn]?"
                r"(?: ponder [a-h][1-8][a-h][1-8][qrbn]?)?",
                actual,):
            raise RuntimeError(f"invalid bestmove after rejected-position recovery: {actual!r}")



def test_input_overflow(engine_path, **options):
    """Discard a fragmented oversized line; retain its following command."""
    diagnostic = "info string rejected command; input line too long"
    with Engine(engine_path, **options) as engine:
        engine.handshake()
        engine.send("position startpos")
        engine.send("isready")
        engine.expect("readyok")
        start = len(engine.lines)

        # Current C buffer capacity is 8192 bytes. No newline yet.
        engine.write_bounded("x" * 8192)
        engine.expect_overflow()
        # The first rejection proves discard mode started before this write.
        engine.write_bounded("y" * 8192)
        engine.write_bounded("quit\nisready\n")
        # quit belongs to the oversized line and MUST NOT execute.
        engine.expect("readyok")

        search_start = len(engine.lines)
        engine.send("go depth 3")
        reply = engine.expect("bestmove")
        if not re.fullmatch(
                r"bestmove [a-h][1-8][a-h][1-8][qrbn]?"
                r"(?: ponder [a-h][1-8][a-h][1-8][qrbn]?)?",
                reply):
            raise RuntimeError(f"invalid bestmove after overflow: {reply!r}")
        if not any(re.match(r"^info depth 3(?:\s|$)", line.strip())
                for line in engine.lines[search_start:]):
            raise RuntimeError("search after overflow did not complete depth 3")
    # Check after shutdown, when all stdout has been collected.
    rejections = sum(line.strip() == diagnostic for line in engine.lines[start:])
    if rejections != 1:
        raise RuntimeError(f"expected one overflow rejection, received {rejections}")


def test_input_overflow_during_search(engine_path, **options):
    """Discard a fragmented oversized line; retain its following command."""
    diagnostic = "info string rejected command; input line too long"
    with Engine(engine_path, **options) as engine:
        engine.handshake()
        engine.send("position startpos")
        engine.send("go infinite")
        engine.send("isready")
        engine.expect("readyok")

        # for rejections count
        start = len(engine.lines)

        # Current C buffer capacity is 8192 bytes. No newline yet.
        engine.write_bounded("x" * 8192)
        engine.expect_overflow()
        # The first rejection proves discard mode started before this write.
        engine.write_bounded("y" * 8192)

        # finishes the discarded line with "quit\nisready\n" and requires "readyok"
        engine.write_bounded("quit\nisready\n")

        # quit belongs to the oversized line and MUST NOT execute.
        engine.expect("readyok")

        # rejecting premature bestmove ...
        engine.no_reply(0.1)

        # send stop and require one syntactically valid bestmove
        engine.send("stop")
        reply = engine.expect("bestmove")
        if not re.fullmatch(
                r"bestmove [a-h][1-8][a-h][1-8][qrbn]?"
                r"(?: ponder [a-h][1-8][a-h][1-8][qrbn]?)?",
                reply):
            raise RuntimeError(f"invalid bestmove after overflow: {reply!r}")

        # run a fresh depth 3 search and check completion
        search_start = len(engine.lines)
        engine.send("go depth 3")
        reply = engine.expect("bestmove")
        if not re.fullmatch(
                r"bestmove [a-h][1-8][a-h][1-8][qrbn]?"
                r"(?: ponder [a-h][1-8][a-h][1-8][qrbn]?)?",
                reply):
            raise RuntimeError(f"invalid bestmove after overflow: {reply!r}")


        if not any(re.match(r"^info depth 3(?:\s|$)", line.strip())
                for line in engine.lines[search_start:]):
            raise RuntimeError("search after overflow did not complete depth 3")

    # Check after shutdown, when all stdout has been collected.
    rejections = sum(line.strip() == diagnostic for line in engine.lines[start:])
    if rejections != 1:
        raise RuntimeError(f"expected one overflow rejection, received {rejections}")


def test_eof_during_overflow(engine_path, **options):
    """verify that absent NL cannot leave the reader stuck in discard mode"""

    diagnostic = "info string rejected command; input line too long"

    with Engine(engine_path, **options) as engine:
        engine.handshake()
        start = len(engine.lines)

        # Enter discard mode without terminating the oversized line.
        engine.write_bounded("x" * 8192)
        engine.expect_overflow()
        engine.write_bounded("unfinished tail")

        # EOF must end discard mode and allow clean shutdown.
        engine.close_input_and_wait()

    rejections = sum(
        line.strip() == diagnostic
        for line in engine.lines[start:]
    )
    if rejections != 1:
        raise RuntimeError(
            f"expected one overflow rejection, received {rejections}"
        )


def test_infinite_capacity_fixture(engine_path, expected_depth, **options):
    """Control an opt-in Fortran fixture, using the ordinary Engine cleanup."""
    with Engine(engine_path, extra_args=("--infinite-fixture",), **options) as engine:
        def read_until(wanted):
            deadline = time.monotonic() + engine.timeout
            while True:
                remaining = deadline - time.monotonic()
                if remaining <= 0:
                    raise RuntimeError(f"timeout waiting for {wanted}")
                try:
                    line = engine.responses.get(timeout=remaining)
                except queue.Empty:
                    raise RuntimeError(f"timeout waiting for {wanted}")
                if line is None:
                    raise RuntimeError(f"EOF while waiting for {wanted}")
                line = line.strip()
                if engine.verbose:
                    print(f"  <-- {line}")
                if line == wanted:
                    return
                if line == "fixture_result":
                    raise RuntimeError("fixture returned before stop")
                if engine._is_reply(line):
                    raise RuntimeError(f"unexpected protocol reply: {line!r}")

        read_until("fixture_ready")
        if expected_depth == 1:
            # Wait for completed search before testing the capacity wait.
            deadline = time.monotonic() + engine.timeout
            while True:
                remaining = deadline - time.monotonic()
                if remaining <= 0:
                    raise RuntimeError("timeout waiting for completed depth 1")
                try:
                    line = engine.responses.get(timeout=remaining)
                except queue.Empty:
                    raise RuntimeError("timeout waiting for completed depth 1")
                if line is None or line == "fixture_result":
                    raise RuntimeError("fixture returned before depth 1 and stop")
                if re.match(r"^info depth 1(?:\s|$)", line):
                    break
                if engine._is_reply(line.strip()):
                    raise RuntimeError(f"unexpected reply: {line!r}")

        engine.send("isready")
        engine.expect("readyok")

        # Require silence at capacity, including absence of new depth reports.
        deadline = time.monotonic() + 0.2
        while True:
            remaining = deadline - time.monotonic()
            if remaining <= 0:
                break
            try:
                line = engine.responses.get(timeout=remaining)
            except queue.Empty:
                break
            raise RuntimeError(f"unexpected output while waiting at capacity: {line!r}")
        if engine.process.poll() is not None:
            raise RuntimeError("fixture exited before stop")

        engine.send("stop")
        read_until("fixture_result")
        # Fixtures exit themselves; close stdin so __exit__ does not send quit.
        engine.close_input_and_wait()
        depths = [int(m.group(1)) for line in engine.lines
                  if (m := re.match(r"^info depth (\d+)(?:\s|$)", line.strip()))]
        expected = [1] if expected_depth == 1 else []
        if depths != expected:
            raise RuntimeError(f"expected depth reports {expected}, received {depths}")

def test_promotion_output(engine_path, **options):
    with Engine(engine_path, **options) as engine:
        engine.handshake()

        engine.send("position fen r7/1P6/8/8/8/8/2k5/K7 w - - 0 1")
        engine.send("isready")
        engine.expect("readyok")

        engine.send("go depth 3")
        reply = engine.expect("bestmove")

        if not re.fullmatch(
            r"bestmove b7a8[qrbn]"
            r"(?: ponder [a-h][1-8][a-h][1-8][qrbn]?)?",
            reply.strip(),
        ):
            raise RuntimeError(
                f"expected forced b7a8 promotion with suffix: {reply!r}"
            )

        # Verify a normal search still completes after the promotion search

        # record the output position
        start = len(engine.lines)

        engine.send("position startpos")
        engine.send("isready")
        engine.expect("readyok")

        engine.send("go depth 3")
        reply = engine.expect("bestmove")
        if not re.fullmatch(
                r"bestmove [a-h][1-8][a-h][1-8][qrbn]?"
                r"(?: ponder [a-h][1-8][a-h][1-8][qrbn]?)?",
                reply,):
            raise RuntimeError(f"invalid bestmove after promotion search: {reply!r}")

        # prove that depth 3 completes, by examining info depth outputs
        completed_depths = []

        for line in engine.lines[start:]:
            match = re.match(r"^info depth (\d+)(?:\s|$)", line.strip())
            if match:
                completed_depths.append(int(match.group(1)))

        if 3 not in completed_depths:
            raise RuntimeError(
                "search after promotion test did not report completed depth 3"
            )


def test_search_score_output(engine_path, **options):
    cases = (
        (
            "ordinary position",
            "rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkq - 0 1",
            "cp",
            None,
        ),
        (
            "mate in one",
            "7k/8/5KQ1/8/8/8/8/8 w - - 0 1",
            "mate",
            1,
        ),
    )

    with Engine(engine_path, **options) as engine:
        engine.handshake()

        for name, fen, expected_kind, expected_value in cases:
            engine.send("position fen " + fen)
            engine.send("isready")
            engine.expect("readyok")
            start = len(engine.lines)

            engine.send("go depth 1")
            engine.expect("bestmove")

            scores = []
            for line in engine.lines[start:]:
                line = line.strip()
                if not re.match(r"^info depth 1(?:\s|$)", line):
                    continue

                match = re.search(
                    r"\bscore (cp|mate) (-?\d+)(?=\s|$)",
                    line,
                )
                if match:
                    scores.append(
                        (match.group(1), int(match.group(2)))
                    )

            if len(scores) != 1:
                raise RuntimeError(
                    f"{name}: expected one depth-one score, "
                    f"received {scores!r}"
                )

            kind, value = scores[0]
            if kind != expected_kind:
                raise RuntimeError(
                    f"{name}: expected {expected_kind}, received {scores[0]!r}"
                )

            if expected_value is not None and value != expected_value:
                raise RuntimeError(
                    f"{name}: expected {expected_kind} {expected_value}, "
                    f"received {kind} {value}"
                )

def test_stop_and_restart(engine_path, **options):
    with Engine(engine_path, **options) as engine:
        engine.handshake()

        engine.send("position startpos")
        engine.send("go infinite")
        engine.send("isready")
        engine.expect("readyok")
        engine.send("stop")

        reply = engine.expect("bestmove")
        if not re.fullmatch(
            r"bestmove [a-h][1-8][a-h][1-8][qrbn]?"
            r"(?: ponder [a-h][1-8][a-h][1-8][qrbn]?)?",
            reply.strip(),
        ):
            raise RuntimeError(
                f"invalid bestmove after stop: {reply!r}"
            )

        engine.send("position fen r7/1P6/8/8/8/8/2k5/K7 w - - 0 1")
        engine.send("isready")
        engine.expect("readyok")
        engine.send("go depth 3")

        reply = engine.expect("bestmove")
        if not re.fullmatch(
            r"bestmove b7a8[qrbn]"
            r"(?: ponder [a-h][1-8][a-h][1-8][qrbn]?)?",
            reply.strip(),
        ):
            raise RuntimeError(
                f"expected promotion after restart: {reply!r}"
            )



def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('engine', nargs='?', default='./ruhe')
    parser.add_argument('--timeout', type=float, default=10.0,
                        help='response/shutdown timeout in seconds (default: 10)')
    parser.add_argument('--verbose', action='store_true')
    parser.add_argument('--boundary-fixture', type=int, choices=(0, 1),
                        help='control a boundary test executable; expected completed depth')
    args = parser.parse_args()
    if args.timeout <= 0:
        parser.error('--timeout must be positive')
    path = str(Path(args.engine).expanduser().resolve())
    if not os.path.isfile(path) or not os.access(path, os.X_OK):
        parser.error(f'engine is missing or not executable: {path}')
    if args.boundary_fixture is not None:
        try:
            test_infinite_capacity_fixture(
                path, args.boundary_fixture, timeout=args.timeout, verbose=args.verbose)
        except (OSError, RuntimeError, subprocess.SubprocessError) as exc:
            print(f'{RED}[FAIL]{RESET} infinite capacity fixture: {exc}', flush=True)
            return 1
        print(f'  {GREEN}[PASS]{RESET} infinite capacity fixture depth {args.boundary_fixture}')
        return 0
    failures = 0
    tests = (test_basic_handshake,
             test_batched_commands,
             test_combined_search_limits,
             test_combined_limits_depth_first,
             test_counter_overflow,
             test_crlf_input,
             test_eof_during_overflow,
             test_eof_during_search,
             test_eof_idle,
             test_fragmented_command,
             test_history_capacity,
             test_input_overflow, 
             test_input_overflow_during_search,
             test_position_and_search,
             test_promotion_output,
             test_rejected_go_recovery,
             test_rejected_position_recovery,
             test_repetition_and_history,
             test_search_preserves_long_history,
             test_search_score_output,
             test_stop_and_restart,
             test_unknown_command_recovery,
             )
    for test in tests:
        try:
            test(path, timeout=args.timeout, verbose=args.verbose)
        except (OSError, RuntimeError, subprocess.SubprocessError) as exc:
            failures += 1
            print(f'{RED}[FAIL]{RESET} {test.__name__}: {exc}', flush=True)
        else:
            print(f'{GREEN}[PASS]{RESET} {test.__name__}', flush=True)
    print(f'{len(tests) - failures}/{len(tests)} tests passed')
    return 1 if failures else 0


if __name__ == '__main__':
    sys.exit(main())
