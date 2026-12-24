# Per-assay sampling rates

Returns the sampling rate associated with each assay of a
`PhysioExperiment`. Rates are matched by name in current assay order.
Untagged assays inherit the object's current
[`samplingRate`](https://x-biosignal.github.io/PhysioExperiment/reference/samplingRate.md).

## Usage

``` r
assaySamplingRates(x)
```

## Arguments

- x:

  A `PhysioExperiment` object.

## Value

A named numeric vector of sampling rates (Hz), one per assay.

## Details

For genuinely multi-rate acquisitions (streams of different length)
prefer the
[`MultiRatePhysioExperiment`](https://x-biosignal.github.io/PhysioExperiment/reference/MultiPhysioExperiment.md)
container; `assaySamplingRates()` is the lightweight per-assay tag for
single-object, equal-length assays.

## References

Crochiere, R. E. & Rabiner, L. R. (1983). Multirate Digital Signal
Processing. Prentice Hall.

## See also

[`setAssaySamplingRate`](https://x-biosignal.github.io/PhysioExperiment/reference/setAssaySamplingRate.md),
[`MultiRatePhysioExperiment`](https://x-biosignal.github.io/PhysioExperiment/reference/MultiPhysioExperiment.md)

## Examples

``` r
pe <- PhysioExperiment(
  S4Vectors::SimpleList(raw = matrix(rnorm(20), 10, 2)), samplingRate = 100)
assaySamplingRates(pe)
#> raw 
#> 100 
```
