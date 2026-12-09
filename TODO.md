# Ruhe development tasks

This file tracks finite deliverables. Routine development practices live in
[README.md](README.md#development-practices); completed historical work belongs
in the developer logs. A checked item records exercised coverage, not proof that
all related edge cases are correct.

## Prepare the 0.2.0 release

Follow [the release guide](docs/release-0.2.md) in order. Historical validation
results do not replace final testing of the selected candidate.

- [x] Complete and commit `docs/dev-log-0.2.md` from the milestone draft; distinguish
  completed work, reported evidence, skipped cases, and outstanding work.
- [x] Add a forward link from the preserved 0.1 log; replace its pre-commit status
  only if the historical milestone commit can be identified reliably.
- [x] Verify `fpm.toml` and runtime identification both report 0.2.0.
- [x] Verify DEBUG is debug-only and all `verify_hash` calls are guarded; rerun
  both profiles after these build-configuration changes and file renames.
- [ ] Inspect ignore rules for generated executables, build products, and virtual
  environments before final staging.
- [x] Select and record a clean candidate commit after code/documentation review.
- [x] Capture compiler, fpm, Python, Fastchess revision, OS, architecture, and
  configured build flags and scripts for min1 and nix51.
- [x] Retain successful `freshen.sh` and Fastchess compliance logs for that same
  candidate on both machines; record separate integration results if run.
- [ ] Commit an evidence summary identifying the tested candidate and log locations.
- [ ] Create and push annotated `v0.2.0` on the validated release commit, then
  verify the remote tag identifies that commit.

## Verified since 0.1

- [x] Search node budgets, retained history, root legality/restoration, and
  graceful MAX_PLY/MAX_PLY-1 behavior, including responsive infinite waiting.
- [x] Live repetition history replacement/rebuilding, bounded long histories,
  malformed position/go recovery, promotion output, and stop/restart accounting.
- [x] Expanded evaluation/cache checks across both colors and special moves.
- [x] int16 counter parsing, round-trip formatting, saturation, resets, and undo.
- [x] Reported 22-case protocol suite and Fastchess's 40 compliance checks in
  both profiles; final release-candidate evidence remains above.
- [x] Unified perft resources and node-count selection; default larger-file
  run reports 629 passed and 127 skipped, covering all positions at depths 1–3.
- [x] Quote-aware operation scanning, numeric validation, parser rejection and
  recovery assertions, and bounded-record reader tests.
- [x] Short controlled fixed-depth and clock games with alternating colors and
  reused processes, saved PGNs/logs, and failure inspection.

## Remaining verification and tooling

- [ ] Add direct score-conversion assertions for ordinary cp, mate 1, mate 2,
  and negative mate distances; retain live score-output regressions.
- [ ] Distinguish duplicate counter operations from matching legacy-FEN metadata
  according to the documented reader policy, with explicit tests.
- [ ] Confirm and enforce the perft depth bound against actual stack usage.
- [ ] Run selected deeper EPD cases beyond the default node limit and retain results;
  do not count parsing or skipping a case as executing it.
- [ ] Record perft dataset sources and redistribution/provenance information.
- [ ] Add structured failure artifacts containing FEN/history, command, limits,
  profile, and reproduction invocation where current diagnostics omit them.
- [ ] Run controlled Fastchess matches with saved PGNs and protocol logs.
- [ ] Verify the workflow on WSL and record its toolchain/configuration.
- [ ] Establish a reproducible strength-testing procedure before reporting ratings
  or improvement claims.

## Hashing and provenance

- [ ] Turn `test/zobrist.inc` into an executed regression with documented key sources.
- [ ] Document internal hash semantics.
- [ ] Verify table provenance, piece/square indexing, turn, castling, and en passant
  conventions before claiming external hash compatibility.

## Search and evaluation improvements

These are proposed features, not capabilities established by 0.2.0.

- [ ] Add quiescence search with correct in-check and terminal handling; adapt
  reference comparisons to the intended leaf semantics.
- [ ] Track and validate a complete principal variation.
- [ ] Integrate transposition storage into search with bound, depth, replacement,
  and mate-score handling tests.
- [ ] Implement and assess move ordering and a history heuristic.
- [ ] Explore principal variation search.
- [ ] Explore late move reductions after the simpler baseline is covered.
- [ ] Expand positional evaluation, including pawn structure.
- [ ] Optimize undo by saving evaluation components, retaining full recomputation
  as the DEBUG oracle.
- [ ] Explore OpenMP input and parallel search as separate changes, consulting
  the threaded-reader ADR.
