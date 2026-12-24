# Coverage of one trial across every stream it names

A trial is usually captured by more than one stream, and they need not
cover it equally: one may have a dropout the others do not. This reports
[`streamCoverage`](https://x-biosignal.github.io/PhysioExperiment/reference/streamCoverage.md)
for each stream the trial's intervals name, so a caller can see whether
a cross-stream comparison over that trial is defensible before making
one.

## Usage

``` r
trialCoverage(x, id, rule = "nominal", gap_factor = 1.5, tolerance = 1e-06)
```

## Arguments

- x:

  A `MultiPhysioExperiment` carrying trial intervals.

- id:

  Trial identifier.

- rule, gap_factor:

  Passed to
  [`streamCoverage`](https://x-biosignal.github.io/PhysioExperiment/reference/streamCoverage.md).

- tolerance:

  Coverage difference below which the streams count as agreeing.

## Value

A data frame with one row per stream: `stream`, `start`, `end`,
`n_present`, `n_expected`, `coverage`, `n_gaps` and
`n_unusable_carried_gaps` – dropouts an earlier window recorded that
this query cannot re-derive, and which therefore leave completeness
undecided rather than confirmed.

## Details

The returned table carries a `consistent` attribute: `FALSE` when the
streams do not agree about how much of the trial they cover.
Disagreement is surfaced rather than resolved – which stream to trust is
not something this function can decide.

## See also

[`streamCoverage`](https://x-biosignal.github.io/PhysioExperiment/reference/streamCoverage.md),
[`trialIntervals`](https://x-biosignal.github.io/PhysioExperiment/reference/trialIntervals.md)
