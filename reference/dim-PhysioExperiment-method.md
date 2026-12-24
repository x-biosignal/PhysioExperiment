# Dim method for PhysioExperiment

Returns the container dimensions on R 4.7 and later. On all R versions,
use `dim(SummarizedExperiment::assay(x, 1L))` to obtain all dimensions
of the first assay when present, including any sample or trial axes.

## Usage

``` r
# S4 method for class 'PhysioExperiment'
dim(x)
```

## Arguments

- x:

  A PhysioExperiment object.

## Value

On R 4.7 and later, the number of time points and channels, as for a
`SummarizedExperiment`. On earlier versions, the full dimensions of the
default assay or `NULL` if there is no default assay.

## References

Huber, W., et al. (2015). "Orchestrating high-throughput genomic
analysis with Bioconductor." *Nature Methods*, 12(2), 115-121.
[doi:10.1038/nmeth.3252](https://doi.org/10.1038/nmeth.3252)

Morgan, M., et al. (2022). "S4Vectors: Foundation of vector-like and
list-like containers in Bioconductor." R package.

## See also

[`length,PhysioExperiment-method`](https://x-biosignal.github.io/PhysioExperiment/reference/length-PhysioExperiment-method.md)
for time point count,
[`nChannels`](https://x-biosignal.github.io/PhysioExperiment/reference/nChannels.md)
for channel count,
[`defaultAssay`](https://x-biosignal.github.io/PhysioExperiment/reference/defaultAssay.md)
for the assay being queried

## Examples

``` r
pe <- PhysioExperiment(
  assays = list(raw = matrix(rnorm(400), nrow = 100, ncol = 4)),
  samplingRate = 100
)
dim(pe)  # 100 4
#> [1] 100   4
```
