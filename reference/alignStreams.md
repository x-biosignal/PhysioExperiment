# Align all streams to the reference rate

Convenience wrapper for `resampleToCommon(x, reference_rate)` using the
shared clock's reference rate.

## Usage

``` r
alignStreams(x)
```

## Arguments

- x:

  A `MultiPhysioExperiment`.

## Value

A single-rate `PhysioExperiment`.

## See also

[`resampleToCommon`](https://x-biosignal.github.io/PhysioExperiment/reference/resampleToCommon.md)
