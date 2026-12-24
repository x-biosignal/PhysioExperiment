# Gaps in a series of sample times

A step between consecutive sample times larger than `gap_factor` times
the nominal period counts as a gap. The factor is an adopted criterion –
it separates acquisition jitter from a dropped sample; it does not prove
that no gap exists – and it is the same criterion PhysioCrossModal uses
to refuse interpolating across one.

## Usage

``` r
detectGaps(times, rate, gap_factor = 1.5, window = NULL, tolerance = NULL)
```

## Arguments

- times:

  Sample times in seconds, ascending.

- rate:

  Nominal sampling rate in Hz.

- gap_factor:

  Multiple of the nominal period above which a step counts as a gap.

- window:

  Optional `c(start, end)`: report only gaps overlapping it.

- tolerance:

  Overlap tolerance; defaults to the tolerance
  [`timeWindow`](https://x-biosignal.github.io/PhysioExperiment/reference/timeWindow.md)
  uses for the same bounds.

## Value

A data frame of `start` and `end` – the sample times the gap lies
between, in the original series, not clipped to `window`.

## Details

Detection runs on the whole series **before** any window is applied, and
the window then selects which gaps to report. Selecting samples first
and differencing afterwards loses exactly the gaps that matter most: a
dropout straddling a window's edge has one of its two bounding samples
outside the window, so the step across it is never formed and the window
looks intact.

A gap that only touches an endpoint of the window is not in it. On a
closed interval the two share a single instant, and the recording does
cover that instant – the same reading of "touching is not overlapping"
that
[`trialIntervals`](https://x-biosignal.github.io/PhysioExperiment/reference/trialIntervals.md)
uses.

## See also

[`streamCoverage`](https://x-biosignal.github.io/PhysioExperiment/reference/streamCoverage.md),
[`timeWindow`](https://x-biosignal.github.io/PhysioExperiment/reference/timeWindow.md)

## Examples

``` r
detectGaps(c(0, 0.1, 0.2, 0.4, 0.5), rate = 10)
#>   start end
#> 1   0.2 0.4
# the same gap, found from a window whose edge cuts through it
detectGaps(c(0, 0.1, 0.2, 0.4, 0.5), rate = 10, window = c(0.25, 0.45))
#>   start end
#> 1   0.2 0.4
```
