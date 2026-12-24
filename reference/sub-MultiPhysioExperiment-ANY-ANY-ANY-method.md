# Subset a MultiPhysioExperiment by time and stream

`x[c(start, end), streams]` is shorthand for
[`timeWindow`](https://x-biosignal.github.io/PhysioExperiment/reference/timeWindow.md)`(x, start, end, streams)`.

## Usage

``` r
# S4 method for class 'MultiPhysioExperiment,ANY,ANY,ANY'
x[i, j, ..., drop = FALSE]
```

## Arguments

- x:

  A `MultiPhysioExperiment`.

- i:

  Numeric vector of length 2: `c(start, end)` in seconds.

- j:

  Character vector of stream names.

- ...:

  Ignored.

- drop:

  Ignored; present for signature compatibility.

## Value

A `MultiPhysioExperiment`.

## Details

This is the former PhysioCrossModal `[` method. Its meaning is
preserved, with one deliberate correction: the old implementation
computed indices as `floor(t * rate) + 1` from the rate alone, which
ignored each stream's start offset and could admit one sample lying
before `start`. Selection is now made on each sample's actual time on
the shared clock. For windows whose bounds land on sample times -
including all zero-offset data with grid-aligned bounds - the selection
is unchanged.
