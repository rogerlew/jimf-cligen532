# CLIGEN `k10` Seed-Stream Contract

- **Package ID:** `20261002-k10-seed-stream-contract`
- **Status:** Completed 2026-10-03
- **Created:** 2026-10-02
- **Target environment:** Forest Linux development machine
- **Repository path on Forest:** `/workdir/jimf-cligen532`
- **Security impact:** None
- **Scientific/reproducibility risk:** High

## Problem

CLIGEN initializes ten independent random-number states, `k1` through `k10`.
The command-line option `-rN` advances `k1` through `k9` by `N` draws but does
not advance `k10`. Since CLIGEN 5.32, observed-input mode calls `randn(k10)`
directly to generate time to peak for each observed precipitation event.

The direct `k10` draw is an intentional 5.32 correction: the previous monthly
array path assigned time to peak only according to CLIGEN-generated wet days,
which left most observed events with zero time to peak. The unresolved contract
question is whether omitting `k10` from `-rN` is a defect. Current evidence says
it probably is: positive `-rN` values select different realizations for other
generated properties but do not directly select a different observed-event
time-to-peak sequence.

## Objective

Establish the intended `-rN` contract with retained source and runtime evidence,
then implement and validate the smallest correction if the evidence supports
advancing `k10` with the other active streams.

## Included

- Reproduce current behavior on Forest with deterministic stochastic and
  observed-mode fixtures.
- Demonstrate whether observed-event time to peak is invariant across positive
  `-rN` values while other generated fields change.
- Compare the current implementation with upstream tags `v5.30`, `v5.32`, and
  later 5.32.x sources.
- Add focused regression coverage for default and positive `-rN` behavior.
- If supported by the evidence, add `randn(k10)` to the positive stream-advance
  loop and document the reproducibility change.
- Validate repeatability, semantic field differences, and the station
  time-to-peak distribution before and after the candidate correction.
- Record whether the same contract should be adopted by
  [`cligen-rs`](https://github.com/rogerlew/cligen-rs/) without changing that
  repository in this package.

## Explicitly out of scope

- Replacing the legacy generator with `cligen-rs`.
- Redesigning the RNG or replacing the ten-stream architecture.
- Restoring or redesigning the commented `-r-1` system-clock behavior.
- Changing `timepk` sampling or the station `timpkd` distribution.
- Publishing a release or binary.
- Updating WEPPpy or its vendored CLIGEN executable.
- Deploying to WEPPcloud production or mutating data under `/geodata` or
  `/wc1`.

## Complexity budget

The smallest permitted source change is one additional `randn(k10)` call in
the positive `-rN` advance loop, plus tests and documentation. Do not change
the RNG algorithm, state constants, `timepk`, observed-data parsing, or climate
file format unless retained evidence proves the narrow correction invalid and
the package is explicitly rescoped.

## Hypotheses

1. `z = randn(k10)` in observed mode is intentional and must remain.
2. With complete observed precipitation, changing positive `-rN` currently
   leaves time-to-peak values identical on the same wet days.
3. Adding `randn(k10)` to the advance loop makes `-rN` select a complete RNG
   realization while preserving determinism and the marginal `timpkd`
   distribution.
4. Default behavior without `-rN`, and explicit `-r0`, remain byte-identical
   after the correction.

## Required experiment matrix

Run the baseline and candidate binaries against the same pinned parameter and
observed files with at least:

- no `-r` option;
- `-r0`;
- `-r1`;
- `-r2`; and
- `-r12345`.

For each case, run twice and retain hashes to prove repeatability. Exercise:

- a continuous stochastic type-5 climate;
- a type-6 observed climate with complete precipitation and temperatures; and
- a small type-6 fixture containing missing-value sentinels, if an existing
  fixture can be used or a synthetic fixture can be documented unambiguously.

Compare parsed fields rather than relying only on whole-file hashes:

- precipitation;
- maximum and minimum temperature;
- storm duration;
- time to peak;
- peak-to-average intensity ratio;
- solar radiation;
- wind velocity and direction; and
- dew point.

## Acceptance criteria

- [x] Baseline evidence confirms or falsifies each hypothesis above.
- [x] The 5.32 source history establishes why observed mode draws directly from
      `k10`.
- [x] A regression test fails against the current positive-`-rN` omission and
      passes with the candidate correction.
- [x] No-option and `-r0` outputs remain byte-identical before and after.
- [x] Each positive `-rN` case is repeatable across duplicate invocations.
- [x] In complete observed mode, positive `-rN` values select different
      time-to-peak sequences after the correction.
- [x] Observed precipitation and supplied temperatures remain unchanged.
- [x] Time-to-peak samples remain consistent with the station `timpkd`
      distribution at a documented tolerance and sample size.
- [x] Optimized and backtrace builds agree semantically and exit successfully.
- [x] Documentation states that correcting `k10` changes historical outputs for
      positive `-rN` invocations.
- [x] No release, downstream vendoring, or deployment occurs under this package.

## Stop conditions

Stop before implementation and record the evidence if:

- source history suggests `k10` was deliberately excluded from `-rN`;
- advancing `k10` changes no observed-mode time-to-peak values;
- default or `-r0` output changes;
- the candidate changes the marginal time-to-peak distribution beyond the
  documented statistical tolerance; or
- validation requires production data mutation or authority outside this
  package.

## Evidence and handoff

Record execution results in `validation.md` and place compact machine-readable
summaries under `artifacts/`. Do not commit large generated climate files when
hashes, parsers, and concise field-difference tables are sufficient. The final
handoff must state the tested Git revision, compiler identity, exact commands,
fixture identities, field-level results, compatibility conclusion, and whether
a separately reviewed release/downstream update is recommended.

## Outcome

Execution confirmed the four hypotheses and no stop condition occurred. The
positive stream-advance loop now advances `k10`; focused regression coverage
and a semantic CLI comparison tool were added. Default and `-r0` output remain
byte-compatible, positive advances are deterministic, both supported builds
agree, and a 36,525-event check passes the station `timpkd` distribution
tolerance. See [`validation.md`](validation.md) and [`artifacts/`](artifacts/)
for the complete evidence.

A separately reviewed versioned release and downstream WEPPpy update are
recommended but were not performed. The same all-stream positive-advance
contract is recommended for `cligen-rs`.

## References

- [`../../random-seed-behavior.md`](../../random-seed-behavior.md)
- [`../20260427_observed-mode-eof-contract-error/README.md`](../20260427_observed-mode-eof-contract-error/README.md)
- `cligen532/cligen.f`: command-line `-rN`, `timepk`, `ranset`, and `randn`
- [Upstream CLIGEN 5 repository](https://github.com/jfrankenberger/cligen5)
- [`cligen-rs`](https://github.com/rogerlew/cligen-rs/)
