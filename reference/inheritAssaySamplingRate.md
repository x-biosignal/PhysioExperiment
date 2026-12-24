# Propagate the sampling rate of a derived assay

For operations that keep the same sample grid, copy the explicit
sampling rate tag of the input to each output. If the input uses the
object's main rate, the outputs inherit it too, even when overwriting a
tagged assay. Use
[`setAssaySamplingRate`](https://x-biosignal.github.io/PhysioExperiment/reference/setAssaySamplingRate.md)
for a changed sample grid.

## Usage

``` r
inheritAssaySamplingRate(x, from, to)
```

## Arguments

- x:

  A `PhysioExperiment` containing the input and output assays.

- from:

  One input assay name or index.

- to:

  One or more output assay names or indices.

## Value

The updated `PhysioExperiment`.

## See also

[`assaySamplingRates`](https://x-biosignal.github.io/PhysioExperiment/reference/assaySamplingRates.md)

## Examples

``` r
a <- matrix(seq_len(10), ncol = 1)
pe <- PhysioExperiment(assays = list(raw = a, scaled = 2 * a), samplingRate = 200)
pe <- setAssaySamplingRate(pe, "raw", 100)
pe <- inheritAssaySamplingRate(pe, "raw", "scaled")
assaySamplingRates(pe)
#>    raw scaled 
#>    100    100 
```
