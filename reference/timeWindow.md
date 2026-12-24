# Select a time window across all streams

Selects, from every stream, the samples whose time on the shared clock
falls in the closed interval `[start, end]`, expressed in seconds
relative to `clock$t0`. Selection uses each sample's actual time, so a
stream's offset is honoured rather than ignored.

## Usage

``` r
timeWindow(
  x,
  start,
  end,
  streams = NULL,
  drop_empty = FALSE,
  complete_only = FALSE
)
```

## Arguments

- x:

  A `MultiPhysioExperiment`.

- start, end:

  Window bounds in seconds relative to `clock$t0` (closed interval,
  `start <= end`).

- streams:

  Optional character vector of stream names to keep.

- drop_empty:

  Exclude non-overlapping streams instead of failing.

- complete_only:

  Keep only trials lying wholly inside the window. By default a trial
  overlapping the window is kept, truncated to it and marked, because
  the trial happened; the excluded ones are recorded either way.

## Value

A `MultiPhysioExperiment` carrying the selected samples.

## Details

`t0` is preserved and each stream's offset is updated to the time of its
first retained sample, so the result sits on the same clock as the
input. The input object is not modified.

A stream that does not overlap the window is an error by default, naming
the streams concerned: silently returning a container with fewer streams
than asked for has been a source of wrong answers. Pass
`drop_empty = TRUE` to exclude them deliberately; the exclusion and its
reason are then recorded in the result's provenance.

## See also

[`streamTimeIndex`](https://x-biosignal.github.io/PhysioExperiment/reference/streamTimeIndex.md),
[`resampleToCommon`](https://x-biosignal.github.io/PhysioExperiment/reference/resampleToCommon.md)

## Examples

``` r
a <- PhysioExperiment(S4Vectors::SimpleList(raw = matrix(rnorm(200), 100, 2)),
                      samplingRate = 100)
b <- PhysioExperiment(S4Vectors::SimpleList(raw = matrix(rnorm(500), 250, 2)),
                      samplingRate = 250)
mpe <- MultiPhysioExperiment(streams = list(a = a, b = b),
                             offsets = c(a = 0, b = 0.2))
w <- timeWindow(mpe, 0.3, 0.5)
vapply(streamTimeIndex(w), function(t) t[1], numeric(1))
#>   a   b 
#> 0.3 0.3 
```
