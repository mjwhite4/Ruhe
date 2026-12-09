# Ruhe — A UCI chess engine in Fortran

**Ruhe** is a hobby chess engine written in modern Fortran by Michael White.
The project began in February 2026 under the name **Unsound**.

**0.2.0 is being prepared** as a correctness and verification milestone following
0.1. Final validation of the release candidate on both development machines and
creation of the release tag remain pending. Controlled games have exercised
engine operation; no calibrated playing-strength rating is claimed.

See [TODO.md](TODO.md) for finite outstanding tasks, the
[0.1 historical log](docs/dev-log-0.1.md), and the
[0.2 release guide](docs/release-0.2.md) for the remaining milestone steps.
The next developer log belongs at `docs/dev-log-0.2.md`.

## Current capabilities

- Bitboard move generation with ray attacks and retained 0x88-derived boundary
  methods; compile-time masks and runtime-initialized ray/vector tables.
- Castling, promotions, en passant, checks, and terminal positions covered by
  position tests and reference perft counts.
- Alpha-beta negamax, iterative deepening, and unpruned reference negamax for
  shallow comparisons. Search retains legal fallbacks at stack capacity.
- Material, piece-square, and game-phase evaluation with make/unmake regression
  checks. Expensive full evaluation and hash assertions are DEBUG-only.
- Retained game history, repetition detection, bounded history storage, checked
  FEN counters, saturation at counter limits, and exact counter restoration.
- UCI handshake, readiness, position setup, depth/node/time limits, clocks and
  increments, infinite search, stop, and quit. Completed iterations report
  `score cp` or `score mate`, depth, nodes, time, and a one-move `pv`.
- Single-threaded search and buffered nonblocking POSIX input through a small C
  interface, including readiness and stop handling during search.
- Malformed-command and input-overflow recovery. The diagnostic `ruhe_state`
  command exposes FEN, retained history, history count, and repetition state.

Quiescence search, principal variation search, complete PV tracking, and search
integration of the tested transposition storage module remain future work.
External Polyglot or Stockfish/Fruit hash compatibility is not established.

## Requirements

- GNU Fortran and a C compiler for `src/uci_input.c`.
- Fortran Package Manager (`fpm`) supporting the manifest features/profiles used
  by this checkout, and runner support for executable copying.
- Bash for the helper scripts; Python 3 for the standard-library protocol suite.
- A POSIX environment. Development tests have passed on macOS/min1 and
  NixOS/nix51. WSL remains unverified; native Windows input is not supplied.
- Optional: `python-chess` for the separate integration suite; Fastchess for
  external compliance checks and matches.

Review compiler/CPU flags in `fpm.toml` and `fpmx.sh` for a new host. Nix may
reject or skip native CPU flags. Define `DEBUG` only for the debug profile;
preprocessing `.f90` and `.F90` does not itself define that macro.

## Build and run

```bash
git clone https://github.com/mjwhite4/Ruhe.git
cd Ruhe
./fpmx.sh build debug
./fpmx.sh build release
```

The wrapper publishes `./ruhe-debug` and `./ruhe` respectively. Intermediate
files remain in fpm's hashed `build/` directories.

Configure a UCI controller with the executable's absolute path, or launch
`./ruhe` and enter these commands one at a time:

```text
uci
isready
position startpos moves e2e4 e7e5
go depth 3
```

Wait for `bestmove`, then enter `quit`. Use `go infinite` followed by `stop`
for an interrupted search. Human-facing commands include `help` and `license`.

## Tests

The combined local workflow is:

```bash
./freshen.sh
```

It runs debug/release builds, fpm tests, Python protocol checks, and the
infinite-search capacity fixtures. Focused commands include:

```bash
./fpmx.sh test debug test_perft_parser
./fpmx.sh test release test_perft
./fpmx.sh test debug test_search_correctness
python3 test/test_uci.py ./ruhe-debug
python3 test/test_uci.py ./ruhe
```

The standard-library protocol suite currently has 22 passing cases in reported
runs. It covers framing, EOF, overflow, recovery, limits, history, promotion,
score output, and interruption/restart. Internal search tests check move legality,
reference scores, restored state, and stack boundaries.

Fastchess has reported all 40 compliance checks passing against both profiles.
Those checks complement the regressions; they do not establish exhaustive UCI
compliance or exact score-conversion arithmetic.

The separate integration suite uses `python-chess` for independent legality and
process/timing checks:

```bash
python3 -m venv .venv-uci
.venv-uci/bin/python -m pip install python-chess
.venv-uci/bin/python test_extra/test_uci_integration.py ./ruhe-debug
.venv-uci/bin/python test_extra/test_uci_integration.py ./ruhe
```

### Perft selection

`test/data/perft.epd` supplies 126 positions and six depths each (756 cases).
`test/data/small_perft.epd` preserves the ten named reference cases.
The reader accepts the documented perft EPD subset and legacy six-field FEN
records. It validates numeric operands and rejects records over 4096 characters.

`RUHE_PERFT_MAX_NODES` defaults to `200000`. A case runs only when its reference
node count is **strictly less** than the limit. Selection applies to each
position/depth case, regardless of depth:

```bash
RUHE_PERFT_MAX_NODES=1000000 ./fpmx.sh test release test_perft
RUHE_PERFT_MAX_NODES=ALL ./fpmx.sh test release test_perft
```

`ALL` may take a very long time. The old separate slow suite and
`RUHE_SLOW_TESTS` switch have been replaced by this selection mechanism.
At the default limit, reported totals are 629 passed/127 skipped for the larger
file and 1 passed/9 skipped for the smaller file. Skipped counts are not executed
coverage. Counts use int64; tests check root restoration. The depth-one shortcut
counts legal moves without making final leaf moves, so those edges do not receive
make/unmake mutation checks.

Perft throughput depends on position, flags, instrumentation, and hardware; it
measures enumeration rather than playing strength.

## Project structure

| Path | Purpose |
| --- | --- |
| `app/` | Application entry point. |
| `src/` | Engine modules/submodules and C input layer. |
| `test/` | fpm tests and shared helpers, including `PerftCasesM.f90`. |
| `test/data/` | Perft reference resources. |
| `test/test_uci.py` | Standard-library live protocol regressions. |
| `test_extra/test_uci_integration.py` | Separate python-chess integration suite. |
| `docs/` | Developer logs, release evidence, and architecture decisions. |
| `fpmx.sh` | Build/test wrapper and executable publication. |
| `freshen.sh` | Combined local verification workflow. |
| `build/` | Generated fpm intermediates. |

## Development practices

Keep changes small, accompany fixes with regression checks, and review staged
changes with `git diff --cached` and `git diff --cached --check`. Run relevant
focused tests while editing and both profiles before a milestone. Keep generated
executables, build products, and virtual environments out of version control.

Before switching machines, commit and push completed work. On the other machine,
check `git status`, fetch, and update before editing. Preserve uncommitted changes
before reconciling branches; avoid discarding work to resolve divergence.

Preserve historical claims in the log for the milestone they describe. Record
new corrections and coverage in the next log. Keep speculative experiments and
reading notes separate from verified capabilities.

## Author and license

Created and maintained by **Michael White**. Ruhe is licensed under
**GPL-3.0-or-later**, as declared in `fpm.toml`; see [LICENSE](LICENSE).
Portions of the logic and architecture are translated or adapted from
[python-chess](https://github.com/niklasf/python-chess) by Niklas Fiekas.
ChatGPT and Gemini have assisted with implementation, debugging, and tests.
