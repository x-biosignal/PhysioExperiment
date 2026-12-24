# Access the streams of a MultiPhysioExperiment

Access the streams of a MultiPhysioExperiment

## Usage

``` r
streams(x)

# S4 method for class 'MultiPhysioExperiment'
streams(x)

streams(x) <- value

# S4 method for class 'MultiPhysioExperiment'
streams(x) <- value
```

## Arguments

- x:

  A `MultiPhysioExperiment`.

- value:

  A named list / SimpleList of `PhysioExperiment` streams.

## Value

`streams()` a `SimpleList`; setter returns the updated object.
