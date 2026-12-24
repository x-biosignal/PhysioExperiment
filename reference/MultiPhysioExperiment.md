# Construct a MultiPhysioExperiment

Holds several `PhysioExperiment` streams on one shared clock. Nothing is
resampled and no synchronisation is estimated.

`MultiRatePhysioExperiment()` is the former name, kept as a
compatibility entry point. It builds the same container and returns the
legacy subclass so that existing `is()` tests keep passing.

## Usage

``` r
MultiPhysioExperiment(
  streams = list(),
  ...,
  t0 = 0,
  offsets = NULL,
  reference_rate = NULL,
  clock = NULL,
  experiments = NULL,
  alignment = NULL
)

MultiRatePhysioExperiment(
  streams = list(),
  ...,
  t0 = 0,
  offsets = NULL,
  reference_rate = NULL,
  clock = NULL,
  experiments = NULL,
  alignment = NULL
)
```

## Arguments

- streams:

  A named list of `PhysioExperiment` streams (or pass them as named
  `...` arguments). A stream with `NA` sampling rate must supply a
  finite numeric timestamp for every sample in `rowData`. See
  [`streamTimeIndex`](https://x-biosignal.github.io/PhysioExperiment/reference/streamTimeIndex.md)
  for recognized columns.

- ...:

  Additional named `PhysioExperiment` streams.

- t0:

  Origin of the shared clock in seconds (default 0). Use `NA` when the
  recording has no known absolute origin.

- offsets:

  Named numeric of per-stream start offsets in seconds relative to `t0`.
  Negative values are allowed. `NULL` (default) assumes a simultaneous
  start.

- reference_rate:

  Default grid rate in Hz for
  [`resampleToCommon`](https://x-biosignal.github.io/PhysioExperiment/reference/resampleToCommon.md).
  Defaults to the highest known stream rate, or `NA` when no stream has
  a nominal rate.

- clock:

  Optional pre-built clock list, used instead of `t0` / `offsets` /
  `reference_rate`.

- experiments:

  Legacy alias for `streams`.

- alignment:

  Legacy alignment `DataFrame` (columns `modality`, `samplingRate`,
  `offset`). Its offsets are adopted; its declared rates are checked
  against the real streams.

## Value

A `MultiPhysioExperiment`.

## Details

Omitting `offsets` declares that the streams started together; that
assumption is recorded in the clock (`offsets_assumed`) rather than
being indistinguishable from a measured alignment. A partially specified
`offsets` is an error rather than being completed with zeros.

## See also

[`streamRates`](https://x-biosignal.github.io/PhysioExperiment/reference/streamRates.md),
[`timeWindow`](https://x-biosignal.github.io/PhysioExperiment/reference/timeWindow.md),
[`resampleToCommon`](https://x-biosignal.github.io/PhysioExperiment/reference/resampleToCommon.md)

## Examples

``` r
kin <- PhysioExperiment(
  S4Vectors::SimpleList(raw = matrix(rnorm(100 * 3), 100, 3)), samplingRate = 100)
emg <- PhysioExperiment(
  S4Vectors::SimpleList(raw = matrix(rnorm(2000 * 2), 2000, 2)), samplingRate = 2000)
mpe <- MultiPhysioExperiment(kinematics = kin, emg = emg)
streamRates(mpe)
#> kinematics        emg 
#>        100       2000 

# a measured alignment: EMG started 137 ms after the clock origin
MultiPhysioExperiment(streams = list(kinematics = kin, emg = emg),
                      offsets = c(kinematics = 0, emg = 0.137))
#> class: MultiPhysioExperiment
#> streams(2): kinematics, emg
#> clock: t0=0 reference_rate=2000 Hz
#>   kinematics: 100 x 3 @ 100 Hz (offset 0 s)
#>   emg: 2000 x 2 @ 2000 Hz (offset 0.137 s)
```
