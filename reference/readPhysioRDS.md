# Read a saved object, migrating a pre-unification container

[`readRDS()`](https://rdrr.io/r/base/readRDS.html) performs no validity
check, so a container saved before the multimodal classes were unified
comes back structurally invalid and says nothing about it; the failure
only surfaces when a slot is first touched. This reader detects that
layout and converts it, reporting what it did.

## Usage

``` r
readPhysioRDS(file, migrate = TRUE, verbose = TRUE)
```

## Arguments

- file:

  Path to an `.rds` file.

- migrate:

  Convert a legacy container (default). When `FALSE` the object is
  returned exactly as stored, and a legacy container is reported with a
  warning rather than silently handed over as invalid.

- verbose:

  Describe the migration.

## Value

The stored object, migrated when applicable.

## Details

The file is only read - it is never rewritten. Save the returned object
somewhere new if the converted form should persist.

## See also

[`migrateContainer`](https://x-biosignal.github.io/PhysioExperiment/reference/migrateContainer.md)
