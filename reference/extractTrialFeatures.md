# Extract scalar trial features across sessions and participants

Applies named feature functions to each selected trial and channel.
Accepts the same recording and hierarchy inputs as
[`aggregateTrialWaveforms()`](https://x-biosignal.github.io/PhysioExperiment/reference/aggregateTrialWaveforms.md).
Trial selection, time-based sample selection, channel matching and
assembly of the feature table are performed together. Pass the returned
object to
[`aggregatePhysioFeatures()`](https://x-biosignal.github.io/PhysioExperiment/reference/aggregatePhysioFeatures.md)
to obtain session, subject or cohort summaries.

## Usage

``` r
extractTrialFeatures(
  x,
  stream,
  FUN,
  assay = "raw",
  channels = NULL,
  strata = NULL,
  include = "complete",
  gap_factor = 1.5,
  ...
)
```

## Arguments

- x:

  A `MultiPhysioExperiment`, uniquely named list of these,
  `PhysioLongitudinal`, or `PhysioCohort`. Each recording must describe
  one subject and session, with unique full trial keys across
  recordings.

- stream:

  Name of the stream to measure.

- FUN:

  Named, nonempty list of feature functions, for example
  `list(amplitude = mean)`. Each receives the numeric sample vector for
  one trial and channel, followed by `...`, and must return one numeric
  value (`NA` is allowed). Functions are responsible for their
  scientific definition and treatment of missing signal values.

- assay:

  Assay name, default `"raw"`.

- channels:

  Channel names. Defaults to all channels, requiring the same names
  across selected recordings; column order may differ.

- strata:

  Trial-table columns to preserve as separate groups in subsequent
  aggregation. Channels are always kept separate.

- include:

  Trial states to process: `"complete"` (default) or explicitly
  `"partial"`, or both. Classification uses every stream described for
  the trial, as in
  [`aggregateTrials()`](https://x-biosignal.github.io/PhysioExperiment/reference/aggregateTrials.md).

- gap_factor:

  Gap criterion passed to
  [`streamCoverage()`](https://x-biosignal.github.io/PhysioExperiment/reference/streamCoverage.md).

- ...:

  Additional fixed arguments passed to every feature function.

## Value

A `physio_trial_features` list containing `data` (one row per selected
trial and channel), `trials` (all trial selections and reasons),
`source_map` (one entry per feature-table row: recording, interval,
original sample indices and sample times), `source_hashes` (full input
recording hashes), `features`, `strata`, `settings` and `checksum`.
Input containers are not modified.

## Details

Sample membership uses the measured time index and the same boundary
tolerance as
[`timeWindow()`](https://x-biosignal.github.io/PhysioExperiment/reference/timeWindow.md).
Samples are neither interpolated nor resampled. For explicitly included
partial trials, features describe the available samples inside the
retained interval; these can differ in duration between trials. Included
trials with unusable retained gap evidence are refused. Trials lacking
the requested stream or interval are recorded as excluded. A recording
without a trial table, ambiguous identity, an incompatible assay/channel
set, an empty selected interval, or a failed feature function causes an
error.

Temporal coverage does not establish signal quality. Missing values are
passed to the feature function; returned `NA` values remain in the table
and require explicit handling when aggregating. Infinite input samples
and infinite feature results are rejected. Feature-function text and
supplied arguments are recorded, but arbitrary external state used by a
callback is not captured; use self-contained functions and explicit
arguments.

Correspondence is established by channel names. Comparable units and
feature definitions remain the caller's responsibility. The returned
checksum detects modification of the extraction result before
aggregation, and references are preserved when continuing aggregation
through further levels.

## See also

[`aggregatePhysioFeatures`](https://x-biosignal.github.io/PhysioExperiment/reference/aggregatePhysioFeatures.md),
[`aggregateTrials`](https://x-biosignal.github.io/PhysioExperiment/reference/aggregateTrials.md),
[`aggregateTrialWaveforms`](https://x-biosignal.github.io/PhysioExperiment/reference/aggregateTrialWaveforms.md)

## Examples

``` r
pe <- PhysioExperiment(assays = list(raw = matrix(0:30, ncol = 1,
  dimnames = list(NULL, "signal"))), samplingRate = 10)
m <- MultiPhysioExperiment(sensor = pe)
trials(m) <- data.frame(subject_id = "P1", session_id = "S1",
                        trial_id = c("T1", "T2"))
trialIntervals(m) <- data.frame(trials(m)[1:3], recording_id = "R1",
  stream = "sensor", start = c(0, 2), end = c(1, 3))
f <- extractTrialFeatures(m, "sensor", FUN = list(amplitude = mean))
f$data
#>   subject_id session_id trial_id channel amplitude
#> 1         P1         S1       T1  signal         5
#> 2         P1         S1       T2  signal        25
aggregatePhysioFeatures(f, "session")$data # mean(c(5, 25)) = 15
#>   subject_id session_id channel amplitude
#> 1         P1         S1  signal        15
```
