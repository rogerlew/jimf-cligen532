# Random-number seed behavior

This document describes the behavior of CLIGEN 5.323 as implemented in
`cligen532/cligen.f`. It covers the command-line `-rN` option and explains
which generated values remain stochastic when CLIGEN reads observed daily
precipitation and temperature data.

## `-rN` advances streams; it does not assign a scalar seed

CLIGEN initializes ten independent random-number generator states, `k1`
through `k10`, to fixed four-integer values in the program's block data. This
makes otherwise identical runs reproducible by default.

Despite being described as a random seed in the command-line help, `-rN` does
not assign `N` to those states. For a positive `N`, argument parsing calls
`randn` `N` times on each stream from `k1` through `k9`, discarding the
results before climate generation begins. Thus, `N` is a stream-advance or
warm-up count.

Consequences:

- The same binary, inputs, options, and `-rN` value produce a reproducible
  sequence.
- Different positive values of `N` select different positions in streams
  `k1` through `k9`.
- `-r0` leaves all compiled-in states unchanged.
- `k10` is not advanced by `-rN`.
- The system-clock implementation for `-r-1` is commented out. In this
  version, `-r-1` therefore leaves the compiled-in states unchanged rather
  than producing nondeterministic seeds.

## Random streams

The streams have the following primary uses:

| State | Primary use |
| --- | --- |
| `k1` | wet/dry occurrence |
| `k2` | maximum temperature |
| `k3` | minimum temperature |
| `k4` | solar radiation |
| `k5` | precipitation amount |
| `k6` | wind direction |
| `k7` | storm intensity and duration gamma variates |
| `k8` | wind velocity |
| `k9` | dew-point temperature |
| `k10` | storm time to peak |

The quality-control routine `ranset` prepares monthly random-number arrays for
most of these parameters. Some storm calculations call their stream directly.

## Stochastic climate generation

For an ordinary continuous stochastic run, such as simulation type 5, random
numbers determine wet/dry occurrence, precipitation amount, maximum and minimum
temperature, solar radiation, wind, dew point, and within-storm properties.
Changing a positive `-rN` value can therefore change nearly every part of the
generated climate.

Because `-rN` does not advance `k10`, it does not directly offset the
time-to-peak stream. It can nevertheless change which days are wet and
therefore when time-to-peak values are consumed and emitted.

## Observed-input mode

Simulation type 6, normally selected with `-O<file> -t6`, reads daily values
from an observed `.prn` file. Each ordinary row supplies precipitation,
maximum temperature, and minimum temperature. CLIGEN preserves those supplied
values, but still runs the weather generator for the other output fields.

Random numbers continue to affect:

- solar radiation;
- wind direction and velocity;
- dew-point temperature;
- storm duration and peak-intensity characteristics; and
- time to peak for observed precipitation events.

Consequently, two observed-mode runs with the same `.prn` data but different
positive `-rN` values can produce different `.cli` files even though their
observed precipitation, maximum-temperature, and minimum-temperature columns
remain the same.

An observed value of `9999` marks precipitation or temperature as missing.
CLIGEN then generates precipitation when precipitation is missing. If either
temperature is marked missing, it enables temperature simulation for that row,
which generates both maximum and minimum temperature. The random streams
therefore affect these replacements as well.

### Observed time-to-peak exception

In type 6, `timepk` obtains a new random value directly from `k10` for each
precipitation event. Since the `-rN` argument-processing loop advances only
`k1` through `k9`, changing `N` does not directly change this initial `k10`
sequence. Observed time to peak is stochastic and reproducible, but it is not
offset by `-rN` in CLIGEN 5.323.

## Source landmarks

The relevant implementation is in `cligen532/cligen.f`:

- command-line `-rN` handling: the `Random Seed Value` argument block;
- compiled-in states: the `block data` initializations for `k1` through `k10`;
- observed-row handling: the type-6 branch in `day_gen`;
- parameter stream generation: `ranset`;
- observed time to peak: `timepk`; and
- the uniform generator and state mutation: `randn`.

This behavior is an implementation description, not a recommendation that
`k10`, `-r-1`, or the command-line terminology remain unchanged. Any change to
these details can alter reproducibility and should be documented and validated
against both stochastic and observed-mode fixtures.
