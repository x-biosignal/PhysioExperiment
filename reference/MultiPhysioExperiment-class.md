# Multimodal container for PhysioExperiment streams

`MultiPhysioExperiment` holds several `PhysioExperiment` streams
recorded together - the classic motion-capture situation of, say, 100 Hz
kinematics alongside 1000 Hz force-plate analog and 2000 Hz EMG, or the
NWB `TimeSeries` / LSL-XDF / C3D POINT+ANALOG pattern. Streams that
happen to share a sampling rate use the same class; nothing about it is
specific to mixed rates.

## Details

Each stream keeps its own sampling rate and length. The container adds
one thing: a shared `clock` that says how the streams line up in time.
There is deliberately no second alignment table - the clock is the
single source of truth, and
[`alignment`](https://x-biosignal.github.io/PhysioExperiment/reference/multiphysio-legacy-accessors.md)
is a view derived from it.

Construction never resamples and never estimates synchronisation.
Holding the time correspondence and converting the signals onto a common
grid
([`resampleToCommon`](https://x-biosignal.github.io/PhysioExperiment/reference/resampleToCommon.md))
are separate steps.

## Slots

- `streams`:

  A `SimpleList` of named `PhysioExperiment` objects.

- `clock`:

  A list describing the shared clock (see above).

## The clock

- `t0`:

  Origin of the shared clock, in seconds. `NA` means the recording has
  no known absolute origin; that absence is preserved rather than
  replaced by a fabricated zero.

- `offsets`:

  Named numeric, one entry per stream, giving where each stream starts
  in seconds relative to `t0`. Negative values are allowed (a stream
  that started before the origin).

- `reference_rate`:

  Default grid rate used when the signals are explicitly converted to a
  common rate. It never overrides a stream's own sampling rate.

- `offsets_assumed`:

  `TRUE` when the offsets were not supplied and simultaneous start was
  assumed. A known common clock and an assumed one are different claims,
  so they are recorded differently.

- `schema`:

  Integer schema version, for migration.

Extra elements are preserved untouched, which is where measured
timestamps, gap records or drift corrections belong.

Measured sample times take priority. An irregular stream can have an
`NA` nominal rate if its time column provides a finite numeric value for
every observation. An empty stream can declare a numeric time column of
length zero. Without measured times, sample `i` sits at
`offset + (i - 1) / samplingRate` seconds relative to `t0`.

## See also

[`MultiPhysioExperiment`](https://x-biosignal.github.io/PhysioExperiment/reference/MultiPhysioExperiment.md)
for the constructor,
[`timeWindow`](https://x-biosignal.github.io/PhysioExperiment/reference/timeWindow.md),
[`resampleToCommon`](https://x-biosignal.github.io/PhysioExperiment/reference/resampleToCommon.md),
[`alignStreams`](https://x-biosignal.github.io/PhysioExperiment/reference/alignStreams.md)
