# CLIGEN `k10` Seed-Stream Contract Validation

- **Completed:** 2026-10-03
- **Baseline revision:** `20b65582e2deffe4793379f942d0d00cd69ccb89`
- **Candidate revision:** baseline plus the documented working-tree change
- **Compiler:** GNU Fortran (Homebrew GCC 16.1.0) 16.1.0
- **Result:** all acceptance criteria passed; the omission was corrected

## Conclusion

The omission of `k10` from the positive `-rN` loop was an inherited oversight,
not an intentional exception. CLIGEN 5.32 intentionally changed type-6
`timepk` to draw directly from `randn(k10)`, but its change did not update the
older loop that advanced only `k1` through `k9`. Adding one discarded
`randn(k10)` draw per positive advance makes `-rN` select one complete RNG
realization.

The correction preserves byte-for-byte output for no option and `-r0`. It
changes only time-to-peak values relative to the baseline when the same
positive `-rN` invocation is compared. Historical positive-`-rN` output is
therefore intentionally not reproducible in that field after the correction.

## Source history

The retained upstream repository was cloned from
`https://github.com/jfrankenberger/cligen5` and inspected at these exact refs:

| Ref | Commit | Finding |
| --- | --- | --- |
| `v5.30` | `38150784dba16b4ab0ba5c053206ca1752ca2615` | `timepk` used the monthly `zx(dax)` value; the positive loop advanced `k1`-`k9`. |
| `v5.32` | `5a26edb738cfd7d015a1f539cba08b203ccf6130` | Added direct type-6 `z = randn(k10)` and disabled monthly type-6 `k10` generation. |
| `v5.321` | `bde57116b261f40c3b22d099d95defb592541092` | Retained direct sampling and the `k1`-`k9` loop. |
| `v5.322` | `6920526ce0648d9b7896b117974c287a518a5f0c` | Retained direct sampling and the `k1`-`k9` loop. |
| upstream `main` | `850b2b12bfb4ccce631fa48956308c4a2028cfc9` | Same relevant behavior as `v5.322`. |

The `v5.30..v5.32` source note states that generated wet days previously drove
time to peak, leaving most observed precipitation events with zero values. The
diff routes type 6 directly to `randn(k10)` and suppresses its monthly random
array. It contains no comment or separate change explaining why the positive
advance loop remained at nine streams. The retained fork's earliest imported
5.32 source (`297a4da4`) has the same combination. This supports retaining the
direct draw and correcting only the positive loop.

## Builds

The checkout's preexisting modified `cligen.o` and `cligen.debug.o` were not
touched. Baseline and candidate trees were built separately under
`/tmp/k10-contract.iQShbp` with the repository-supported command:

```text
make clean && make all
```

This exercised the `all`, `cligen532`, and `cligen532_backtrace` targets in
`cligen532/makefile`. The supported `clean` target was also used. Binary
identities were:

| Build | Baseline SHA-256 | Candidate SHA-256 |
| --- | --- | --- |
| optimized | `8839f7d9291a4db9b65058fbcd4cade8619dd8dfa04bcd17c39097fb86415041` | `4244088c7c54086780ad6cc1b76e7654f7f6cf299f177e878f9d8d9970969021` |
| backtrace | `fac31c8c5d01642fd68319a2530a7f5a8c9c221ba52bd0e020791ced59d0ccf4` | `99278f2e04a1ff755379ef12ae1fc3b50096806f51622ed62913b2de05ac05aa` |

The compiler emitted only existing legacy-Fortran warnings about deleted
language features. Both targets built and every runtime case exited zero.

## Fixtures

| Fixture | SHA-256 | Use |
| --- | --- | --- |
| `db/2015_par_files/or354811.par` | `0ce7141d6e0146fffe3025789b61bde17e253ca5826795db5ab60af2c678695a` | LEABURG station parameters and stochastic type 5 |
| retained `gridmet_observed_4182_1980-1991.prn` | `32c2f99f576e2117276c4bfe9d34b67fe0ec80008b6d97110487cef2f0b59027` | complete type-6 precipitation and temperatures |
| synthetic `missing.prn` | `56e0a54b96c45720088ea0e70c7aa1a1080362c84f694f971a1e268ee11ab4cc` | first 366 retained rows, with precipitation, one/both temperatures, and all three set to `9999` on documented rows 3-7 |
| synthetic `all-wet-1901-2000.prn` | `f6aec187cc7203718f3b4413ce1bb5bb11b6e93ffdae6ead08a9d78c6ca14af5` | 36,525-event distribution check |

The retained complete fixture came from the prior observed-EOF package at
`/workdir/wepp-forest/docs/ablation/20260427_intriguing-kingmaker_p980_hillslope_eof-stmget/artifacts/repro/source_wepp1/climate/`.
Synthetic rows used the required fixed-width six-`I5` representation. All-wet
rows used precipitation `10`, maximum temperature `60`, and minimum
temperature `40`.

## Experiment matrix

Each baseline and candidate case ran twice with an identical command line and
output filename. Every duplicate pair was byte-identical. Optimized and
backtrace whole-file hashes were also identical for every case, so the hashes
below apply to both builds. The complete structured table is in
[`artifacts/matrix.csv`](artifacts/matrix.csv).

| Mode | Seed | Records | Baseline SHA-256 | Candidate SHA-256 | Candidate changes vs baseline |
| --- | ---: | ---: | --- | --- | ---: |
| stochastic | default | 4,383 | `de058d38...f3022` | `de058d38...f3022` | 0 |
| stochastic | `r0` | 4,383 | `e3cabebe...ba88` | `e3cabebe...ba88` | 0 |
| stochastic | `r1` | 4,383 | `5c424f23...5e36` | `1699b675...8026` | 1,854 time-to-peak records |
| stochastic | `r2` | 4,383 | `e514c8b8...8722` | `bfb0d83a...d7bc` | 1,786 time-to-peak records |
| stochastic | `r12345` | 4,383 | `9cd2e3b2...71f0` | `b2f30ec7...bf96` | 1,794 time-to-peak records |
| observed | default | 4,383 | `ad5a46a4...07ca` | `ad5a46a4...07ca` | 0 |
| observed | `r0` | 4,383 | `4491e640...f96a` | `4491e640...f96a` | 0 |
| observed | `r1` | 4,383 | `1c2836d1...7f99` | `073d3b89...3409` | 2,183 time-to-peak records |
| observed | `r2` | 4,383 | `bd8fd348...c9e1` | `1816f530...5171` | 2,194 time-to-peak records |
| observed | `r12345` | 4,383 | `b3578d3c...ca31` | `07193a83...b627` | 2,214 time-to-peak records |
| missing | default | 366 | `feac3fc7...fe1` | `feac3fc7...fe1` | 0 |
| missing | `r0` | 366 | `ae72de8f...179a` | `ae72de8f...179a` | 0 |
| missing | `r1` | 366 | `6eb58550...6aac` | `a08ef5eb...7c6b` | 176 time-to-peak records |
| missing | `r2` | 366 | `10dfbbe3...f444` | `4f221a15...a479` | 182 time-to-peak records |
| missing | `r12345` | 366 | `674cd612...1a78` | `6bce578b...f2d0` | 181 time-to-peak records |

The no-option and `-r0` baseline/candidate files are byte-identical in all
three modes. For every positive case, the only baseline/candidate semantic
difference is time to peak.

## Field-level behavior

The comparison harness parses the ten daily fields and reports date-qualified
SHA-256 hashes and changed-record counts. The field order below is
precipitation, duration, time to peak, peak-to-average intensity, maximum
temperature, minimum temperature, solar radiation, wind velocity, wind
direction, and dew point.

Complete observed positive-seed changes versus no option were:

| Build | Seed | P | Dur | TP | IP | Tmax | Tmin | Rad | WV | WD | Dew |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| baseline | `r1` | 0 | 2,358 | 0 | 2,243 | 0 | 0 | 4,325 | 4,239 | 4,290 | 4,295 |
| baseline | `r2` | 0 | 2,323 | 0 | 2,212 | 0 | 0 | 4,328 | 4,256 | 4,296 | 4,311 |
| baseline | `r12345` | 0 | 2,359 | 0 | 2,243 | 0 | 0 | 4,330 | 4,264 | 4,299 | 4,281 |
| candidate | `r1` | 0 | 2,358 | 2,183 | 2,243 | 0 | 0 | 4,325 | 4,239 | 4,290 | 4,295 |
| candidate | `r2` | 0 | 2,323 | 2,194 | 2,212 | 0 | 0 | 4,328 | 4,256 | 4,296 | 4,311 |
| candidate | `r12345` | 0 | 2,359 | 2,214 | 2,243 | 0 | 0 | 4,330 | 4,264 | 4,299 | 4,281 |

This confirms the baseline defect and confirms that observed precipitation and
supplied temperatures remain fixed. Candidate `r1`, `r2`, and `r12345` have
different time-to-peak field hashes from each other.

For stochastic mode, candidate positive-seed changes versus no option were:

| Seed | P | Dur | TP | IP | Tmax | Tmin | Rad | WV | WD | Dew |
| ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| `r1` | 2,733 | 2,745 | 2,581 | 2,743 | 4,353 | 4,335 | 4,325 | 4,239 | 4,290 | 4,350 |
| `r2` | 2,780 | 2,759 | 2,619 | 2,751 | 4,351 | 4,342 | 4,328 | 4,256 | 4,296 | 4,346 |
| `r12345` | 2,890 | 2,901 | 2,750 | 2,895 | 4,360 | 4,338 | 4,330 | 4,264 | 4,299 | 4,352 |

The missing-sentinel fixture also exercised generated replacements. Its
candidate positive-seed differences included 0-2 precipitation replacements,
four maximum and minimum temperature replacements, and 176-182
baseline/candidate time-to-peak changes. No field other than time to peak
changed between baseline and candidate.

## Distribution check

The large-sample type-6 fixture supplied 36,525 wet events. The check compared
the empirical time-to-peak CDF with the LEABURG station's 12-bin `timpkd` CDF,
linearly interpolated as `timepk` does. Expected probabilities account for the
CLI's 0.01 rounding. The acceptance tolerance was the two-sided
Dvoretzky-Kiefer-Wolfowitz bound at `alpha = 0.001`, `D <= 0.0102005`.

| Case | Maximum CDF deviation | Result |
| --- | ---: | --- |
| baseline, default | 0.0028961 | pass |
| baseline, `r12345` | 0.0028961 | pass |
| candidate, default | 0.0028961 | pass |
| candidate, `r12345` | 0.0024479 | pass |

Baseline default and `r12345` are identical because the baseline does not
advance `k10`; candidate `r12345` selects a different sequence while remaining
well inside the statistical tolerance. Machine-readable results are in
[`artifacts/distribution-summary.json`](artifacts/distribution-summary.json).

## Implementation and regression coverage

The source change adds only `fx=randn(k10)` to the positive `-rN` loop and a
comment stating the ten-stream contract. It does not alter `timepk`, the RNG,
compiled states, `timpkd`, the commented `-r-1` block, or file formats.

`test/cli_field_compare.py` provides the semantic parser and comparison report.
`test/test_k10_seed_stream.py` builds the candidate plus an otherwise identical
legacy variant and asserts:

- no-option and `-r0` outputs are byte-compatible;
- candidate duplicate runs are byte-identical;
- `r1` and `r2` change only observed time to peak relative to the legacy code;
  and
- candidate `r1` and `r2` select different time-to-peak sequences.

## Compatibility and recommendations

The correction is format-compatible but reproducibility-affecting for every
positive `-rN` invocation: stochastic and observed climates can receive new
time-to-peak values. Consumers that compare historical files byte-for-byte or
depend on exact storm timing must pin the old binary or knowingly regenerate
their baselines. No-option, `-r0`, observed inputs, RNG states, and all other
fields preserve their existing contracts.

A separately reviewed patch release and downstream WEPPpy binary update are
recommended so the compatibility change can be named and coordinated. Neither
was performed by this package. `cligen-rs` should adopt the same semantic
contract: a positive advance count must advance all ten independent streams,
including the stream used for direct observed-event time-to-peak sampling. It
should also test default/zero compatibility and explicitly document that its
exact sequences need not match historical CLIGEN positive-`-rN` output unless
legacy compatibility is intentionally offered.
