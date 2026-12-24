# Convert a pre-unification multimodal container

Rebuilds a container saved when the multimodal class carried
`experiments` / `alignment` / `sampleMap` / `couplingResults` into the
unified
[`MultiPhysioExperiment`](https://x-biosignal.github.io/PhysioExperiment/reference/MultiPhysioExperiment.md).

## Usage

``` r
migrateContainer(object, verbose = TRUE)

# S4 method for class 'MultiPhysioExperiment'
updateObject(object, ..., verbose = FALSE)
```

## Arguments

- object:

  A legacy container (or any object; non-legacy input is returned
  unchanged).

- verbose:

  Emit a message describing what was carried over.

- ...:

  Ignored.

## Value

A
[`MultiPhysioExperiment`](https://x-biosignal.github.io/PhysioExperiment/reference/MultiPhysioExperiment.md).

## Details

Two things are deliberately not converted:

- The old model had **no absolute origin**, so `clock$t0` is set to `NA`
  rather than to a fabricated zero.

- `sampleMap` and the cached `couplingResults` have no counterpart in
  the unified model. They are carried into `clock$migrated_from` with
  their origin rather than dropped, and the cache is **not** reused: it
  was keyed without reference to the signals or the clock, so nothing
  here can show it still matches its inputs.

The declared sampling rates in the old alignment table are checked
against the real streams; a disagreement is reported rather than
silently resolved.

## See also

[`readPhysioRDS`](https://x-biosignal.github.io/PhysioExperiment/reference/readPhysioRDS.md)

## Examples

``` r
# round-trips a current object unchanged
m <- MultiPhysioExperiment(a = PhysioExperiment(
  assays = list(raw = matrix(0, 10, 2)), samplingRate = 10))
identical(migrateContainer(m), m)
#> [1] TRUE
```
