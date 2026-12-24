# Trial intervals on a stream

The time span each trial occupies, per recording and per stream. Because
the same trial can be captured by several devices with different spans,
the interval table is keyed on
`(subject_id, session_id, trial_id, recording_id, stream)`.

## Usage

``` r
trialIntervals(x)

trialIntervals(x, allow_overlap = FALSE) <- value
```

## Arguments

- x:

  A `MultiPhysioExperiment`.

- allow_overlap:

  Overlapping intervals on the same recording and stream are refused by
  default, because two trials claiming the same samples is usually a
  mistake in the table rather than a property of the experiment. Pass a
  non-empty character reason to allow them; the reason is kept on the
  table so the decision is visible later.

- value:

  A data frame with the five key columns plus `start` and `end` in
  seconds on the shared clock.

## Value

The interval table, or the modified container.

## Details

An interval that contains a gap **is stored**: the trial happened, and
refusing it would erase that. Whether the span can be analysed is a
separate question, answered by
[`streamCoverage`](https://x-biosignal.github.io/PhysioExperiment/reference/streamCoverage.md)
at the point of use. Invalid input is refused: reversed or non-finite
bounds, an unknown stream, a duplicate key, or an interval lying wholly
outside the recording.

## See also

[`trials`](https://x-biosignal.github.io/PhysioExperiment/reference/trials.md),
[`streamCoverage`](https://x-biosignal.github.io/PhysioExperiment/reference/streamCoverage.md)
