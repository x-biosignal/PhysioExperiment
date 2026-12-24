# Does a stream carry measured sample times?

Regular streams put sample `i` at `offset + (i - 1) / rate`. A stream
that carries measured timestamps - because the acquisition reported
them, or because it has gaps or drift - is not on that grid, and
operations that can only work with a regular grid must say so rather
than approximate.

## Usage

``` r
hasMeasuredTimes(x, stream = NULL)
```

## Arguments

- x:

  A `MultiPhysioExperiment`.

- stream:

  Stream name, or `NULL` for all streams.

## Value

Logical, named when `stream` is `NULL`.

## See also

[`streamTimeIndex`](https://x-biosignal.github.io/PhysioExperiment/reference/streamTimeIndex.md)
