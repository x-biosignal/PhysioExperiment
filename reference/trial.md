# Extract one trial

Selects the trial's span with
[`timeWindow`](https://x-biosignal.github.io/PhysioExperiment/reference/timeWindow.md),
so the selection, the boundary tolerance, the clock and the provenance
all follow the same rules as any other window.

## Usage

``` r
trial(x, id, streams = NULL, ...)
```

## Arguments

- x:

  A `MultiPhysioExperiment`.

- id:

  Trial identifier.

- streams:

  Optional stream names to keep.

- ...:

  Passed to
  [`timeWindow`](https://x-biosignal.github.io/PhysioExperiment/reference/timeWindow.md).

## Value

A `MultiPhysioExperiment` covering the trial.

## See also

[`trialIntervals`](https://x-biosignal.github.io/PhysioExperiment/reference/trialIntervals.md),
[`timeWindow`](https://x-biosignal.github.io/PhysioExperiment/reference/timeWindow.md)
