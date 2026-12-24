# Every trial of one subject, across sessions

Lists the trial tables of all sessions in a `PhysioLongitudinal`,
carrying the session each row came from. Without that column the rows
would be ambiguous: the same `trial_id` legitimately recurs in different
sessions.

## Usage

``` r
subjectTrials(x)
```

## Arguments

- x:

  A `PhysioLongitudinal`.

## Value

A data frame of trials with a `session` column.

## Details

A hierarchy with no trials returns an empty table with the same columns,
not an error – "this subject has no trials recorded" is an answer.

## See also

[`cohortTrials`](https://x-biosignal.github.io/PhysioExperiment/reference/cohortTrials.md),
[`trials`](https://x-biosignal.github.io/PhysioExperiment/reference/trials.md)
