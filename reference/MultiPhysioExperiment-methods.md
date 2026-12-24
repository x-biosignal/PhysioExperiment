# Display, size and stream-extraction methods for MultiPhysioExperiment

Display, size and stream-extraction methods for MultiPhysioExperiment

## Usage

``` r
# S4 method for class 'MultiPhysioExperiment'
length(x)

# S4 method for class 'MultiPhysioExperiment'
names(x)

# S4 method for class 'MultiPhysioExperiment,ANY,ANY'
x[[i, j, ...]]

# S4 method for class 'MultiPhysioExperiment'
dim(x)

# S4 method for class 'MultiPhysioExperiment'
show(object)
```

## Arguments

- i:

  Stream name or index (for `[[`).

- j, ...:

  Ignored.

- object, x:

  A `MultiPhysioExperiment`.

## Value

[`length()`](https://rdrr.io/r/base/length.html) the number of streams;
[`dim()`](https://rdrr.io/r/base/dim.html) a matrix of per-stream
`c(nsamples, nchannels)`; `[[` the selected `PhysioExperiment` stream;
`show()` is called for its side effect.
