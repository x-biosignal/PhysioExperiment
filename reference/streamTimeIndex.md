# Sample times of a stream on the shared clock

Returns measured times from `rowData` in order of precedence
(`time_from_t0`, `xdf_time`, `time_seconds`), or
`offset + (i - 1) / samplingRate` for a regular grid. Times are seconds
relative to `clock$t0`. The original order is preserved, including clock
resets. No nominal rate is inferred.

## Usage

``` r
streamTimeIndex(x, stream = NULL)
```

## Arguments

- x:

  A `MultiPhysioExperiment`.

- stream:

  Stream name (or `NULL` for a named list of all streams).

## Value

Numeric time vector (seconds from `t0`) for the stream, or a named list
of such vectors when `stream` is `NULL`.

## See also

[`timeWindow`](https://x-biosignal.github.io/PhysioExperiment/reference/timeWindow.md),
[`resampleToCommon`](https://x-biosignal.github.io/PhysioExperiment/reference/resampleToCommon.md)
