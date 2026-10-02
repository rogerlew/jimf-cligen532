# Forest Execution Prompt

Work in `/workdir/jimf-cligen532` on the Forest Linux development machine.
Execute the package defined in:

```text
docs/work-packages/20261002-k10-seed-stream-contract/package.md
```

Read these documents before acting:

```text
docs/work-packages/README.md
docs/random-seed-behavior.md
docs/work-packages/20260427_observed-mode-eof-contract-error/README.md
README.md
```

## Mission

Determine conclusively whether omission of `k10` from the positive `-rN`
stream-advance loop is a defect. Preserve the intentional CLIGEN 5.32 behavior
that obtains observed-event time to peak directly from `randn(k10)`. If retained
source and runtime evidence supports the package hypotheses, implement the
smallest correction, add regression coverage, and validate the scientific and
reproducibility contracts.

## Safety and authority

- Work only in the Forest development checkout and disposable `/tmp`
  directories.
- Do not mutate `/geodata`, `/wc1`, production runs, or retained source
  fixtures.
- Do not publish binaries, tag or create a release, push changes, update
  WEPPpy, modify `cligen-rs`, or deploy anything.
- Do not change `z = randn(k10)`, the RNG algorithm, compiled-in state values,
  `timpkd`, or file formats.
- Preserve unrelated working-tree changes. Stop if they overlap required source
  or test files and cannot be separated safely.

## Execution sequence

1. Record `git status`, HEAD, compiler version, binary hashes, and available
   build targets. Identify any existing suitable fixtures before creating new
   ones.
2. Inspect the local source and upstream `v5.30`, `v5.32`, and current 5.32.x
   versions. Record the exact diff that introduced direct type-6 `k10`
   sampling and whether any evidence explains the `-rN` omission.
3. Build an unmodified baseline using repository-supported optimized and
   backtrace targets. Keep its binaries separate from candidate binaries.
4. Implement a small parser or comparison harness that reports per-field hashes
   or differences for CLI daily records. It must distinguish time to peak from
   duration and peak-to-average intensity.
5. Run the package experiment matrix twice per case against the baseline.
   Demonstrate determinism and characterize the exact influence of `-rN` in
   stochastic and observed modes.
6. Add an automated regression test that captures the intended contract. The
   test must include unchanged no-option/`-r0` behavior and changed observed
   time-to-peak behavior for at least two positive `-rN` values.
7. If the evidence supports correction, add `fx=randn(k10)` to the positive
   `-rN` advance loop only. Do not reactivate the commented `-r-1` block in this
   package.
8. Rebuild candidate optimized and backtrace binaries and repeat the complete
   matrix.
9. Perform a documented distribution check against the station `timpkd` CDF
   with a sufficiently large event sample. Explain the sample size, statistic,
   and tolerance; do not claim scientific validity from file differences alone.
10. Update `docs/random-seed-behavior.md` and source comments to describe the
    validated contract and compatibility effect.
11. Write `validation.md` in the package directory. Store compact structured
    evidence in `artifacts/` if useful, and run `git diff --check` plus all
    repository-supported tests.

## Required final report

Report:

- the baseline and candidate revisions and binary hashes;
- compiler and build commands;
- fixture paths and hashes;
- source-history conclusion;
- baseline and candidate results for every matrix case;
- duplicate-run reproducibility results;
- field-level observed and stochastic differences;
- time-to-peak distribution method and result;
- exact source and test changes;
- remaining compatibility risks;
- whether a versioned release and downstream WEPPpy update are recommended;
  and
- the corresponding contract recommendation for `cligen-rs`.

If any stop condition in `package.md` is reached, do not force an
implementation. Record the blocking evidence and return a bounded diagnostic
handoff.
