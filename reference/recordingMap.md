# How trials map onto recordings

One trial can be captured by several devices, so this table allows more
than one row per trial and is unique on
`(subject_id, session_id, trial_id, recording_id)`.

## Usage

``` r
recordingMap(x)

recordingMap(x) <- value
```

## Arguments

- x:

  A `MultiPhysioExperiment`.

- value:

  A data frame with the four key columns, `time_correspondence`, and
  `reference` / `offset`.

## Value

The recording map, or the modified container.

## Details

`time_correspondence` states what is known about placing the recordings
relative to one another:

- `"measured"`:

  The relative times were measured - a shared trigger, say. `reference`
  names what they are measured against (a common clock or a reference
  `recording_id`) and `offset` gives the value in seconds. Elapsed time
  between trials may be computed.

- `"order_only"`:

  Only the order is known. Elapsed time may not be computed - row order
  is not a duration.

- `"unknown"`:

  Nothing relates the recordings.

A row may declare `"measured"` while leaving `reference` or `offset`
missing: the table records what was declared, and
[`elapsedBetweenTrials`](https://x-biosignal.github.io/PhysioExperiment/reference/elapsedBetweenTrials.md)
refuses to compute from it. The state name alone never authorises a
duration.

## See also

[`elapsedBetweenTrials`](https://x-biosignal.github.io/PhysioExperiment/reference/elapsedBetweenTrials.md),
[`trials`](https://x-biosignal.github.io/PhysioExperiment/reference/trials.md)
