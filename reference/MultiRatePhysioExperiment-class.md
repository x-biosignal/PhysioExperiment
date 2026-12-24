# Legacy multi-rate container

`MultiRatePhysioExperiment` is the former name of what is now
[`MultiPhysioExperiment-class`](https://x-biosignal.github.io/PhysioExperiment/reference/MultiPhysioExperiment-class.md).
It survives as an empty subclass so that objects saved under the old
name keep loading, validating and dispatching, and so that code testing
`is(x, "MultiRatePhysioExperiment")` keeps working. It adds no slots and
no second clock model.

## Details

New code should use
[`MultiPhysioExperiment`](https://x-biosignal.github.io/PhysioExperiment/reference/MultiPhysioExperiment.md).
