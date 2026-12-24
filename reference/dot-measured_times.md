# Measured sample times of a stream, if it has any

Measured sample times of a stream, if it has any

## Usage

``` r
.measured_times(pe, complete = FALSE)
```

## Arguments

- pe:

  A `PhysioExperiment`.

- complete:

  Require a numeric vector with a finite time for each row.

## Value

Numeric vector of measured times in seconds relative to the clock
origin, or `NULL` when the stream carries none and its times are
regular.
