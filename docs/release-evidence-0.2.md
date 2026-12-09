# Ruhe 0.2.0 release evidence

## Tested candidate

Ruhe commit: `258b0895b98fc62715341598f02f708c1ba9f5ea`

Both machines validated this candidate. The published release is identified
below.

## Environments

| Item | min1.local | nix51 |
| --- | --- | --- |
| OS | macOS 26.2, build 25C56 | NixOS 26.05 (Yarara) |
| Kernel | Darwin 25.2.0 | Linux 6.18.47 |
| Architecture | arm64 | x86_64 |
| GNU Fortran | Homebrew GCC 16.2.0 | GCC 15.2.0 |
| fpm | 0.14.0 alpha | 0.13.0 alpha, command fortran-fpm |
| Python | 3.12.16 | 3.13.15 |
| Environment capture, UTC | 2026-12-09T19:10:11Z | 2026-12-09T19:41:09Z |

Environment capture times are not necessarily test execution times.

## Validation results

On both machines:

- freshen.sh completed successfully, with freshen=0 and tee=0.
- The workflow exercised debug and release builds and fpm suites.
- The protocol suite passed 22/22 cases in both profiles.
- Infinite-search capacity fixtures passed at completed depths zero and one.
- Fastchess compliance passed all 40 checks for each executable, with
  compliance=0 and tee=0.

Fastchess revision:
`07fc150ac666f0c4e590810d63bce4d280ef8d2e`

Fastchess tracked sources had no reported modifications. The min1 checkout
contained untracked diagnostic text files. The nix51 Ruhe checkout contained
untracked cranking.sh; tracked candidate files were unchanged.

## Retained evidence

Evidence directories on the respective machines:

- min1: ~/ruhe-release-evidence/258b0895b98fc62715341598f02f708c1ba9f5ea/min1.local/
- nix51: ~/ruhe-release-evidence/258b0895b98fc62715341598f02f708c1ba9f5ea/nix51/

Files include environment.txt, freshen.log, compliance-ruhe-debug.log,
compliance-ruhe.log, fastchess-revision.txt, and copies of fpm.toml,
fpmx.sh, and freshen.sh.

These are local retained artifacts, not publicly hosted downloads.
Pipeline exit statuses were additionally confirmed from terminal transcripts.

The saved manifest and scripts record the configured build flags.
This summary does not independently establish the complete effective compiler
invocations for every build.

## Scope and limitations

Validation used default perft selection: expected_nodes < 200000.
Reported totals were 629 passed/127 skipped for perft.epd and
1 passed/9 skipped for small_perft.epd. Skipped cases were not executed.

DEBUG is no longer globally enabled for release builds. Full-hash
verification calls remain DEBUG-only.

The separate python-chess integration suite is not claimed as rerun for
this candidate. Compliance results cover the checks performed by the
recorded Fastchess revision, not exhaustive UCI correctness.

No calibrated playing-strength rating or external hash compatibility
is established.

## Release relationship

Released as annotated tag `v0.2.0`.

Release commit: `5bb87724c7b4394f8f401729867bc816270a3577`

Tested code candidate: `258b0895b98fc62715341598f02f708c1ba9f5ea`

The release commit differs from the tested candidate only in TODO.md and
this evidence summary. Engine source, build configuration, and tests are
unchanged. The tag was pushed to origin, and its remote commit target
was verified against the local target.

Subsequent documentation updates do not move the published release tag.
