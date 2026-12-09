# Ruhe 0.2.0 release guide

Proceed one checkpoint at a time. Do not create the release tag until final
validation succeeds on both machines. No release tag has been created by these
instructions.

## 1. Complete the historical record

Keep `dev-log-0.1.md` as the historical snapshot. Add a link to
`dev-log-0.2.md`; do not rewrite old coverage gaps as though they were fixed then.
If its original milestone commit cannot be reliably identified, say so rather
than choosing a recent commit.

Create `dev-log-0.2.md` from the draft prepared in the development discussion.
Review completed work against source and retained runs. Include the discovery
that DEBUG had also been enabled in release, its correction, and the resulting
requirement to rerun release tests. Do not imply all earlier release runs omitted
DEBUG checks. Full hash verification calls are intentionally DEBUG-only.

Distinguish the 22-case standard-library protocol suite, separate python-chess
integration suite, Fastchess compliance, and controlled games. Record deeper
perft cases as skipped until actually executed. Leave rating and external hash
compatibility claims unestablished.

Checkpoint: review README, TODO, both developer logs, manifest, runtime version,
and staged changes together. Commit the preparation work before gathering final
candidate evidence.

## 2. Identify the candidate

On the first machine:

```bash
git status --short
git rev-parse HEAD
git push
```

Require a clean working tree and record the full commit ID. On the second
machine, first preserve any local work, then:

```bash
git pull --ff-only
git status --short
git rev-parse HEAD
```

Both machines must test the same clean commit. Do not resolve divergent branches
by discarding work. If code, flags, or tests change after validation, select a new
candidate and repeat the affected validation.

## 3. Capture environment and validation evidence

Choose an evidence directory outside the repository to keep the candidate clean.
Use a different directory per candidate and machine. From a Bash shell in the
repository root:

```bash
candidate=$(git rev-parse HEAD)
host_label=min1  # use nix51 on the other machine
evidence_dir="$HOME/ruhe-release-evidence/$candidate/$host_label"
mkdir -p "$evidence_dir"

{
  date -u '+%Y-%m-%dT%H:%M:%SZ'
  git rev-parse HEAD
  git status --short
  uname -a
  gfortran --version
  fpm --version
  python3 --version
} > "$evidence_dir/environment.txt" 2>&1

cp fpm.toml fpmx.sh freshen.sh "$evidence_dir/"
```

Record OS details (`sw_vers` on macOS, `/etc/os-release` on NixOS), any relevant
Nix shell/compiler configuration, and effective flags shown by verbose builds if
the saved configuration alone does not establish them. Do not dump the entire
environment; it may contain credentials.

Retain both output streams and preserve failures through pipelines:

```bash
set -o pipefail
./freshen.sh 2>&1 | tee "$evidence_dir/freshen.log"
```

Continue only if the command succeeds. Check the transcript includes both
profiles, all 22 protocol cases, parser/reader assertions, and both infinite
capacity fixtures. Note perft selection and skipped totals. Ensure no inherited
RUHE_PERFT_MAX_NODES changes the intended default selection; record any explicit
selection used.

For a sibling Fastchess checkout, record its exact revision and local changes:

```bash
git -C ../fastchess rev-parse HEAD > "$evidence_dir/fastchess-revision.txt"
git -C ../fastchess status --short >> "$evidence_dir/fastchess-revision.txt"
../fastchess/fastchess --compliance ./ruhe-debug 2>&1 | tee "$evidence_dir/compliance-debug.log"
../fastchess/fastchess --compliance ./ruhe 2>&1 | tee "$evidence_dir/compliance-release.log"
```

Run each compliance command separately and confirm success before continuing.
If Fastchess is installed elsewhere, record its version/source identity and the
actual path instead. If the separate python-chess suite is part of this release's
validation scope, run it against both executables and retain logs and dependency
versions too. Do not describe a suite as rerun unless it was.

Checkpoint: share the candidate IDs and final summaries from both machines.
Keep all failures and corrective changes identifiable rather than overwriting
failed evidence as if it never occurred.

## 4. Commit the evidence summary

Add `docs/release-evidence-0.2.md` containing:

- Full tested candidate commit ID.
- Per-machine OS, architecture, tool versions, and build configuration.
- Commands, results, perft selection, and dates of final validation.
- Fastchess revision and compliance results for both profiles.
- Retained log locations or durable published artifacts.
- Known limitations and any checks not rerun.

Commit the summary and final log status. If this final commit changes only
documentation, identify the tested code candidate explicitly and note the
documentation-only difference. If it changes executable behavior, build settings,
or tests, validate the new candidate before tagging.

## 5. Create and verify the release tag

First check clean status, inspect the final commit, and confirm the tag does not
already exist locally or remotely:

```bash
git status --short
git log -1 --oneline
git tag --list v0.2.0
git ls-remote --tags origin 'refs/tags/v0.2.0*'
```

If absent and all checkpoints are complete:

```bash
git tag -a v0.2.0 -m "Ruhe 0.2.0: correctness and verification milestone"
git push origin main
git push origin v0.2.0
git rev-parse 'v0.2.0^{commit}'
git ls-remote --tags origin 'refs/tags/v0.2.0*'
```

For an annotated tag, the remote `refs/tags/v0.2.0^{}` entry is the tagged commit;
compare it with the local commit ID above. Do not overwrite an existing published
tag. A GitHub Release page and binary packages are optional separate deliverables.

Checkpoint: record the published tag and release commit in the evidence summary
or release page. Any later documentation commit need not move the tag.
