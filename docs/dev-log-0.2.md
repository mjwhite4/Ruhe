# Ruhe 0.2 — correctness hardening and reproducible verification

**Author:** Michael White
**Previous milestone:** [Ruhe 0.1](dev-log-0.1.md)
**Status:** milestone preparation; release commit and tag pending.

## Milestone

Ruhe 0.2 strengthens the minimal search and UCI engine established in 0.1.
The emphasis is on retained game history, reversible state, bounded search,
malformed-input recovery, and independent verification.

This milestone does not establish a playing-strength rating or complete
UCI compliance. Proposed search improvements remain separate work.

## Evidence

This record summarizes development discussions, inspected source revisions,
and Michael's reported test runs since the 0.1 milestone.

Debug and release tests have been exercised on macOS/min1 and NixOS/nix51
throughout development. The final release candidate must still be identified
by commit, tested on both machines, and accompanied by retained logs.

The standard-library Python protocol suite currently reports 22/22 passing.
Fastchess reported all 40 checks passing against both debug and release
executables. These results describe the exercised checks, not exhaustive
protocol validation.

During milestone preparation, the manifest was found to define DEBUG
globally, including for release builds. That global definition was removed,
and verify_hash bindings, implementation, and calls remain DEBUG-only.
Earlier release-profile results therefore do not establish execution without
DEBUG instrumentation. Final validation must cover the corrected profiles.

## Search correctness and stack boundaries

- Added search-level node-budget assertions, including interruption during
  an incomplete iteration.
- Checked returned moves against saved legal root moves.
- Strengthened root-restoration checkpoints.
- Added tests at MAX_PLY and MAX_PLY - 1 for nonterminal positions,
  checkmate, and stalemate.
- Preserved a legal fallback when stack capacity prevents further search.
- Made infinite search wait responsively at capacity until stopped,
  without repeatedly reporting increasing completed depths.
- Added controlled process fixtures for readiness and stop at capacity,
  checking retained results and completed depth.

## Game history and reversible state

- Separated retained game-history count from search-stack position.
- Bounded repetition scans by available history after loading a FEN.
- Tested history → equivalent FEN-only position → history through live
  UCI commands, checking that repetition state is cleared and rebuilt.
- Added long-history search tests, including a 101-ply history followed
  by completed depth-three search and identical root-state snapshots.
- Added history-capacity rejection and recovery checks.

A FEN's move counters do not reconstruct its preceding positions.
Repetition detection uses retained history rather than inferring history
from the halfmove clock.

## Evaluation and counters

- Expanded cached/full evaluation and undo checks across captures,
  promotions, underpromotions, castling, and en passant.
- Covered both colors and capture promotions.
- Added asymmetric color-reflection evaluation checks.
- Validated and round-tripped FEN counters through their int16 limits.
- Saturated counter increments at their representable maxima.
- Verified pawn/capture halfmove-clock resets and fullmove increments
  after Black moves.
- Checked exact restoration of counters on undo.
- Corrected serialization buffers that truncated larger counter values.

Compact counter storage remains intentional. Saturation prevents integer
wraparound; undo restores saved state rather than reversing saturated
arithmetic.

## UCI input and recovery

Expanded process tests cover:

- Basic and batched handshakes, fragmented commands, and CRLF input.
- EOF while idle, searching, and discarding oversized input.
- Input overflow while idle and during search.
- Rejected go commands followed by valid searches.
- Rejected position commands, including malformed FEN counters and an
  illegal move after a valid move-list prefix.
- Atomic position updates: rejected input preserves the previous position
  and retained history.
- Stop followed by a new position and search, checking response accounting.
- Required promotion suffixes in live bestmove output.
- Long histories, counter saturation, and state preservation.

The diagnostic ruhe_state command exposes FEN, retained moves, history count,
and repetition state for debugging and regression assertions.

## Search score output

Completed-iteration info lines now include score cp or score mate.
Live tests cover ordinary centipawn output and a known mate in one.

Fastchess accepts the exercised info-line format. Exact conversion arithmetic,
including positive and negative mate distances beyond mate in one, remains
a separate regression item.

## Perft resources and selection

- Added the 126-position reference file with six depth/count operations
  per position: 756 cases.
- Preserved the ten earlier named reference positions in small_perft.epd.
- Unified fast and deeper perft execution under one reader and runner.
- Replaced the separate slow-test switch with RUHE_PERFT_MAX_NODES.

The default limit is 200000 reference nodes. A case runs when its expected
node count is strictly less than the limit. ALL selects every case.

At the default limit, reported results for perft.epd are 629 passed and
127 skipped. For small_perft.epd they are one passed and nine skipped.
These results do not establish execution of the skipped deeper cases.

Counts are parsed and compared as int64 values. Existing root-restoration
checks remain part of the perft assertions.

## Perft reader and parser

The reader supports a documented subset:

- Four-field EPD with D<n>, hmvc, fmvn, and quoted id operations.
- Legacy six-field FEN records followed by perft operations.
- Default counters of zero and one when omitted.
- Compatibility with a final operation lacking a terminating semicolon.

The operation scanner preserves semicolons inside quoted strings,
consumes terminators, exposes empty operations, and diagnoses unterminated
quoted strings.

Numeric parsing requires decimal digits and checks conversion and field
bounds. Parser failures return a status and diagnostic; callers decide
whether to terminate.

Parser regressions cover equivalent input dialects, metadata following
depth operations, quoted identifiers, duplicate depths, conflicting
counters, malformed numbers, empty operations, and successful parsing
after rejection.

A bounded nonadvancing record reader rejects input exceeding 4096
characters instead of silently truncating it. Tests cover records below,
at, and above capacity, empty records, and oversized whitespace records.

A deliberate assertion reversal produced the expected failure and exit
status 1. Restoring the assertion returned both profiles to passing.

This is a perft-resource reader, not a general-purpose EPD implementation.

## Development workflow

- freshen.sh runs the debug and release build/test workflow, including
  protocol tests and infinite-search capacity fixtures.
- Focused parser tests provide fast feedback without running perft.
- Regression checks accompany diagnosed defects.
- Test failures propagate a nonzero process status.
- Git staging checks identify whitespace problems before committing.

## Remaining work

- Record the final release commit, tool versions, build flags, platforms,
  and retained verification logs.
- Preserve dataset provenance and redistribution information.
- Add direct score-conversion tests for centipawns and signed mate distances.
- Distinguish duplicate counter operations from matching legacy-FEN metadata
  where the documented input policy requires it.
- Confirm the supported perft-depth bound against stack usage.
- Run selected deeper reference cases and retain their results.
- Run controlled Fastchess matches with saved PGNs and protocol logs.
- Authenticate hash-table provenance and any external compatibility claim.
- Develop strength testing before reporting ratings or improvements.

Quiescence search, complete principal variations, transposition-table
integration, move ordering, and parallelism remain future improvements
unless separately implemented and verified.
