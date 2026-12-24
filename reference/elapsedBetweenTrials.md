# Elapsed time between two trials

Returns the seconds between the starts of two independently recorded
trials.

## Usage

``` r
elapsedBetweenTrials(x, from, to)
```

## Arguments

- x:

  A `MultiPhysioExperiment`.

- from, to:

  Trial identifiers.

## Value

Numeric seconds from `from` to `to`.

## Details

This is refused unless the recordings are actually placed relative to
one another. Declaring `time_correspondence = "measured"` is not enough:
the rows must also carry a `reference` and an `offset`, and both trials
must be measured against the *same* reference, since offsets on
different references are not comparable. `"order_only"` and `"unknown"`
are refused outright - the order in which recordings were made is not a
duration, and turning one into the other would fabricate a measurement.

An absent absolute origin (`clock$t0` of `NA`) is a different matter and
does not block this: what is needed is the correspondence between
recordings, not an absolute time.

## See also

[`recordingMap`](https://x-biosignal.github.io/PhysioExperiment/reference/recordingMap.md)
