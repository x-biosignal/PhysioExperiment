# Hold several independently recorded trials together

When each trial is its own recording, the trials belong to one session
but the signals live in separate containers. A trial set holds those
containers alongside the map that says which trial each one carries and
how the recordings are placed relative to one another.

## Usage

``` r
trialSet(recordings = list(), map = NULL)
```

## Arguments

- recordings:

  A named list of `MultiPhysioExperiment` objects, named by
  `recording_id`.

- map:

  A data frame with `subject_id`, `session_id`, `trial_id`,
  `recording_id`, `time_correspondence` and, for `"measured"`,
  `reference` and `offset`.

## Value

An object of class `physio_trial_set`.

## Details

**No common time axis is fabricated.** Each recording keeps its own
clock, and the second does not start where the first left off. Whether
elapsed time between trials can be computed is decided by
`time_correspondence` in the map, exactly as for
[`recordingMap`](https://x-biosignal.github.io/PhysioExperiment/reference/recordingMap.md)
on a single container.

Every `recording_id` in the map must name a recording that is actually
held; a map referring to a recording kept elsewhere is the situation
this structure exists to end.

## See also

[`recordings`](https://x-biosignal.github.io/PhysioExperiment/reference/recordings.md),
[`recordingMap`](https://x-biosignal.github.io/PhysioExperiment/reference/recordingMap.md),
[`elapsedBetweenTrials`](https://x-biosignal.github.io/PhysioExperiment/reference/elapsedBetweenTrials.md)

## Examples

``` r
rec <- function() MultiPhysioExperiment(emg = PhysioExperiment(
  assays = list(raw = matrix(rnorm(100), 50, 2)), samplingRate = 50))
ts <- trialSet(
  recordings = list(R1 = rec(), R2 = rec()),
  map = data.frame(subject_id = "P1", session_id = "S1",
                   trial_id = c("T1", "T2"), recording_id = c("R1", "R2"),
                   time_correspondence = "measured", reference = "trigger",
                   offset = c(0, 12.5)))
elapsedBetweenTrials(ts, "T1", "T2")
#> [1] 12.5
```
