# Coverage of a time span by a stream's samples

Reports how much of `[start, end]` a stream actually covers. The
distinction the return value keeps is between what was **observed** and
what was **derived**: `n_present` is a count of real samples, while
`n_expected` and `coverage` depend on an assumed sampling scheme and are
`NA` when that scheme cannot decide them.

## Usage

``` r
streamCoverage(x, stream, start, end, rule = "nominal", gap_factor = 1.5)
```

## Arguments

- x:

  A `MultiPhysioExperiment`.

- stream:

  Stream name.

- start, end:

  Bounds in seconds on the shared clock (closed interval, the same
  meaning and tolerance as
  [`timeWindow`](https://x-biosignal.github.io/PhysioExperiment/reference/timeWindow.md)).

- rule:

  Name of the rule for `n_expected`. `"nominal"` counts the grid points
  of step `1/rate` inside the interval, anchored on the stream's first
  sample time and using the same tolerance as
  [`timeWindow`](https://x-biosignal.github.io/PhysioExperiment/reference/timeWindow.md).
  Any other value reports `n_expected` and `coverage` as `NA`.

- gap_factor:

  Multiple of the nominal period above which a step counts as a gap.

## Value

A list with `n_present`, `n_expected`, `coverage`, `gaps` (a data frame
of `start`/`end`) and `rule` (its `name`, `gap_factor`, the grid
`anchor` and `step`, and the `basis` the expected count rests on).

## Details

Gaps are reported as intervals, not as a shortfall in a count, so a
caller can see *where* the recording stops. A step between measured
sample times larger than `gap_factor` times the nominal period counts as
a gap; that factor is an adopted criterion shared with
PhysioCrossModal's interpolation guard, and it separates acquisition
jitter from a dropped sample rather than proving that no gap exists.

For a stream with no measured times the sample times are reconstructed
from the start offset and the rate, so no gap can be found. That is a
consequence of the reconstruction, not a measurement, and `rule$basis`
says so.

`n_expected` counts the points of a reference grid that fall inside the
interval. It is not `(end - start) * rate`, which measures a span rather
than a grid and overstates the count whenever the bounds do not land on
sample times – a whole, evenly sampled stream would then read as
incomplete for being asked about off its own sample times. The grid has
step `1/rate` and is anchored on the stream's first sample time; for a
measured stream that anchor is an assumption, and `rule$anchor`,
`rule$step` and `rule$basis` report which grid was used.

## See also

[`timeWindow`](https://x-biosignal.github.io/PhysioExperiment/reference/timeWindow.md),
[`hasMeasuredTimes`](https://x-biosignal.github.io/PhysioExperiment/reference/hasMeasuredTimes.md)

## Examples

``` r
pe <- PhysioExperiment(assays = list(raw = matrix(1:5, ncol = 1)),
                       samplingRate = 10,
                       rowData = S4Vectors::DataFrame(
                         time_from_t0 = c(0, 0.1, 0.2, 1.2, 1.3)))
streamCoverage(MultiPhysioExperiment(a = pe), "a", 0, 1.3)
#> $n_present
#> [1] 5
#> 
#> $n_expected
#> [1] 14
#> 
#> $coverage
#> [1] 0.3571429
#> 
#> $gaps
#>   start end
#> 1   0.2 1.2
#> 
#> $rule
#> $rule$name
#> [1] "nominal"
#> 
#> $rule$gap_factor
#> [1] 1.5
#> 
#> $rule$anchor
#> [1] 0
#> 
#> $rule$step
#> [1] 0.1
#> 
#> $rule$carried_gaps
#> [1] 0
#> 
#> $rule$unusable_carried_gaps
#> [1] 0
#> 
#> $rule$basis
#> [1] "measured sample times, counted against a grid of step 0.1 s with its anchor assumed at the stream's first measured sample (t = 0)"
#> 
#> $rule$carried_basis
#> NULL
#> 
#> 
```
