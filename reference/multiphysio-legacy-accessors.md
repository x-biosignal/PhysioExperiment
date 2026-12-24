# Legacy accessors for the multimodal container

These are the names the container carried when it lived in
PhysioCrossModal. They are kept so existing code runs unchanged and
return the same types they always did: `experiments()` a plain named
`list` (not a `SimpleList`), `modalities()` a character vector,
`samplingRates()` a named numeric, `nModalities()` an integer.

## Usage

``` r
experiments(x)

# S4 method for class 'MultiPhysioExperiment'
experiments(x)

experiments(x) <- value

# S4 method for class 'MultiPhysioExperiment'
experiments(x) <- value

modalities(x)

# S4 method for class 'MultiPhysioExperiment'
modalities(x)

samplingRates(x)

# S4 method for class 'MultiPhysioExperiment'
samplingRates(x)

nModalities(x)

# S4 method for class 'MultiPhysioExperiment'
nModalities(x)

alignment(x)

# S4 method for class 'MultiPhysioExperiment'
alignment(x)

alignment(x) <- value

# S4 method for class 'MultiPhysioExperiment'
alignment(x) <- value
```

## Arguments

- x:

  A `MultiPhysioExperiment`.

- value:

  For `experiments<-` a named list of streams; for `alignment<-` a
  `DataFrame` with `modality` and `offset` columns.

## Value

As described above; setters return the modified object.

## Details

`alignment()` is a *view* computed from the clock, not a stored second
copy. Assigning to it writes back into the clock, so the two can never
disagree.
