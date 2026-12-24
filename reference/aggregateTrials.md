# Aggregate per-trial features, choosing what counts as a trial

Selects rows from the trial table and hands them to
[`aggregatePhysioFeatures`](https://x-biosignal.github.io/PhysioExperiment/reference/aggregatePhysioFeatures.md).
The aggregation itself - the equal weighting of immediate children at
each level, the link back to source rows, the checksum - is unchanged:
choosing which trials take part is a selection of input rows, not a
reweighting.

## Usage

``` r
aggregateTrials(
  x,
  level,
  features = NULL,
  include = "complete",
  rule = "nominal",
  gap_factor = 1.5,
  ...
)
```

## Arguments

- x:

  A `MultiPhysioExperiment` carrying a trial table.

- level:

  Target level, passed to
  [`aggregatePhysioFeatures`](https://x-biosignal.github.io/PhysioExperiment/reference/aggregatePhysioFeatures.md).

- features:

  Feature column names on the trial table.

- include:

  Which states take part: any of `"complete"`, `"partial"`, `"unknown"`,
  `"undescribed"`. Defaults to `"complete"` – only trials shown to be
  whole take part unless another state is named.

- rule, gap_factor:

  Passed to
  [`streamCoverage`](https://x-biosignal.github.io/PhysioExperiment/reference/streamCoverage.md)
  when judging completeness.

- ...:

  Passed to
  [`aggregatePhysioFeatures`](https://x-biosignal.github.io/PhysioExperiment/reference/aggregatePhysioFeatures.md).

## Value

A list with `aggregate` (the aggregation result), `counts` (one entry
per state plus `n_included` / `n_excluded`), `states` (the state of
every trial) and `excluded`.

## Details

Each trial is classified before anything is averaged, because averaging
a truncated trial together with whole ones silently mixes different
amounts of evidence:

- `"complete"`:

  Every stream the trial names covers it fully.

- `"partial"`:

  A stream covers less of the interval than it asks for. The interval
  was cut by a window, or it runs past the end of the recording, or
  [`streamCoverage`](https://x-biosignal.github.io/PhysioExperiment/reference/streamCoverage.md)
  reports a dropout inside it.

- `"unknown"`:

  Completeness cannot be decided here. Coverage is undecidable; or a gap
  an earlier window recorded cannot be re-derived under this query's
  rate or `gap_factor`, so the dropout can be neither confirmed nor
  ruled out; or the stream holds more samples in the interval than its
  declared rate predicts – nothing is missing, but the grid does not
  describe it. None of these is the same as complete.

- `"undescribed"`:

  No interval is recorded for the trial, so nothing describes its
  extent. Excluded by default: a trial table of per-trial values with no
  intervals is a job for
  [`aggregatePhysioFeatures`](https://x-biosignal.github.io/PhysioExperiment/reference/aggregatePhysioFeatures.md)
  directly, or ask for `include = "undescribed"` here.

Every judgement comes from
[`streamCoverage`](https://x-biosignal.github.io/PhysioExperiment/reference/streamCoverage.md)
– the shortfall, the dropout it reports, and what it says it could not
re-derive – so a trial is excluded by the same rule that reports the
problem rather than by a second definition of it.

The states are decided in that order: shown to be short, then unable to
tell, then shown to be whole. Losing the evidence for a gap therefore
never promotes a trial to `"complete"` – a question that can no longer
be answered is not an answer of yes – while a shortfall this query can
still demonstrate outranks a record it cannot reuse.

## See also

[`aggregatePhysioFeatures`](https://x-biosignal.github.io/PhysioExperiment/reference/aggregatePhysioFeatures.md),
[`trialIntervals`](https://x-biosignal.github.io/PhysioExperiment/reference/trialIntervals.md),
[`streamCoverage`](https://x-biosignal.github.io/PhysioExperiment/reference/streamCoverage.md)
