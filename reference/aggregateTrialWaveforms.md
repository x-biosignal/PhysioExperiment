# Align and average trial waveforms through the experimental hierarchy

Evaluates one stream on an explicitly supplied trial-relative grid, then
averages trials, sessions and subjects with equal weight at each level.
Measured sample times take priority over reconstructed sampling times.

## Usage

``` r
aggregateTrialWaveforms(
  x,
  stream,
  grid,
  align = c("start", "phase"),
  level = c("session", "subject", "cohort"),
  assay = "raw",
  channels = NULL,
  strata = NULL,
  anchors = NULL,
  include = "complete",
  gap_factor = 1.5,
  na.rm = FALSE
)
```

## Arguments

- x:

  A `MultiPhysioExperiment`, a named list of these recordings, a
  `PhysioLongitudinal`, or a `PhysioCohort`. Each recording must carry
  trial and interval tables for one subject and session. For a trial
  set, pass `recordings(x)` with these tables populated; map rows alone
  do not define waveform intervals. Duplicate full trial keys are
  rejected.

- stream:

  One stream name, evaluated separately from other modalities.

- grid:

  Finite, strictly increasing evaluation points. For `start`, seconds
  relative to the alignment start; for `phase`, fractions in `[0,1]`. No
  output grid or sampling rate is inferred.

- align:

  Either `start` or `phase`. Phase maps each trial's supplied start and
  end to zero and one; this changes its time scale.

- level:

  Target: `session`, `subject`, or `cohort`.

- assay:

  Name of the two-dimensional numeric signal assay.

- channels:

  Unique channel names. By default all channels are used and their sets
  must agree across included recordings. Column order may differ.

- strata:

  Trial-table columns, such as condition, kept separate at every
  aggregation level. Modalities and channels are never averaged
  together.

- anchors:

  Optional data frame with subject_id, session_id, trial_id, start and
  end, keyed uniquely by the first three columns. Times use each
  recording's local shared clock. Without this table, the union of all
  stream intervals defines each trial's anchors, preserving inter-stream
  offsets. Windowed inputs require explicit anchors: a cropped boundary
  is not an original trial onset. A supplied start may also be an event
  alignment time.

- include:

  Trial states to include: `complete` by default, or explicitly
  `partial`. Selection uses the coverage of all intervals named by the
  trial, as in
  [`aggregateTrials`](https://x-biosignal.github.io/PhysioExperiment/reference/aggregateTrials.md).
  Unknown or undescribed trials cannot be included.

- gap_factor:

  Gap criterion passed to
  [`streamCoverage`](https://x-biosignal.github.io/PhysioExperiment/reference/streamCoverage.md).

- na.rm:

  If FALSE, any unavailable aligned value causes an error. TRUE omits it
  pointwise; an all-missing group is retained with mean NA and zero
  contributing trials. This can change contributing units along the
  waveform.

## Value

A list with `data` (mean waveform by output unit, channel and grid
point), `counts` (immediate-child counts and `n_trials`, the number of
finite contributing original trial values), `aggregate` (the full
hierarchical result), `aligned` (selected trial values), `sample_map`
(record, stream, channel, bracketing original row indices, interpolation
weight and missingness reason for each aligned row), `trials` (all trial
states and selections), `anchors`, `settings`, source hashes, and a
result `checksum`.

## Details

Linear interpolation uses adjacent finite samples inside the selected
stream's trial interval. There is no extrapolation, interpolation across
reported gaps, or skipping over missing signal values. Exact samples at
gap boundaries remain usable. Included trials with unusable retained gap
evidence are refused. The output is an interpolated representation, not
antialias filtering; preprocess signals appropriately before choosing a
coarser grid.

Channel names establish correspondence, not compatible units or
physiology. The caller must provide comparable assays and units. Source
hashes include times, selected signal values, channel metadata and
interval/trial tables. Interpolation indices refer to rows in the input
recording, including when that recording was previously windowed. Inputs
themselves are not modified.

[`aggregatePhysioFeatures`](https://x-biosignal.github.io/PhysioExperiment/reference/aggregatePhysioFeatures.md)
performs the hierarchy and preserves intermediate results and source-row
links. The waveform SD or a confidence interval is not estimated: trials
are not treated as independent participants.

## See also

[`aggregateTrials`](https://x-biosignal.github.io/PhysioExperiment/reference/aggregateTrials.md),
[`streamTimeIndex`](https://x-biosignal.github.io/PhysioExperiment/reference/streamTimeIndex.md)

## Examples

``` r
pe <- PhysioExperiment(assays = list(raw = matrix(0:30, ncol = 1,
  dimnames = list(NULL, "signal"))), samplingRate = 10)
m <- MultiPhysioExperiment(sensor = pe)
trials(m) <- data.frame(subject_id = "P1", session_id = "S1",
                         trial_id = c("T1", "T2"))
trialIntervals(m) <- data.frame(trials(m)[1:3], recording_id = "R1",
  stream = "sensor", start = c(0, 2), end = c(1, 3))
z <- aggregateTrialWaveforms(m, "sensor", grid = c(0, 0.5, 1))
z$data
#>   subject_id session_id channel grid_index value coordinate
#> 1         P1         S1  signal          1    10        0.0
#> 2         P1         S1  signal          2    15        0.5
#> 3         P1         S1  signal          3    20        1.0
z$counts
#>   output_row feature n_units n_used n_missing n_source n_trials
#> 1          1   value       2      2         0        2        2
#> 2          2   value       2      2         0        2        2
#> 3          3   value       2      2         0        2        2
```
