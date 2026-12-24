# Every trial in a cohort

Lists the trials of every subject, carrying both the subject and the
session. The same `trial_id` under two subjects has to stay
distinguishable, which is why the subject travels with the row rather
than being inferred.

## Usage

``` r
cohortTrials(x)
```

## Arguments

- x:

  A `PhysioCohort`.

## Value

A data frame of trials with `subject` and `session` columns.

## See also

[`subjectTrials`](https://x-biosignal.github.io/PhysioExperiment/reference/subjectTrials.md)
