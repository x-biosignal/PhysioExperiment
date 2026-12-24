# Trials recorded in a container

The trial table records that a trial happened. It is keyed on
`(subject_id, session_id, trial_id)` and is unique on that composite:
`trial_id` alone is not assumed unique across subjects.

## Usage

``` r
trials(x)

trials(x) <- value
```

## Arguments

- x:

  A `MultiPhysioExperiment`.

- value:

  A data frame with `subject_id`, `session_id`, `trial_id` and
  optionally `condition` and `observed`.

## Value

The trial table, or the modified container.

## Details

A trial that took place outside the recording is carried here with
`observed = FALSE` rather than as an interval with out-of-range times.

## See also

[`trialIntervals`](https://x-biosignal.github.io/PhysioExperiment/reference/trialIntervals.md),
[`trial`](https://x-biosignal.github.io/PhysioExperiment/reference/trial.md)
