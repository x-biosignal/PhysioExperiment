test_that("explicit times preserve irregular streams without a nominal rate", {
  # A reset in the device clock must not reorder the observations.
  times <- c(0.5, 1.4, 0.2)
  for (column in c("time_from_t0", "xdf_time", "time_seconds")) {
    rd <- S4Vectors::DataFrame(time = times)
    names(rd) <- column
    pe <- PhysioExperiment(list(raw = matrix(1:3)), rowData = rd)
    x <- MultiPhysioExperiment(sensor = pe)
    expect_true(methods::validObject(x))
    expect_identical(streamRates(x), c(sensor = NA_real_))
    expect_identical(commonClock(x)$reference_rate, NA_real_)
    expect_true(hasMeasuredTimes(x, "sensor"))
    expect_identical(streamTimeIndex(x, "sensor"), times)
    expect_equal(streamTimeIndex(timeWindow(x, 0.4, 1.5), "sensor"), times[1:2])
  }
})

test_that("typed timestamps survive a zero-row stream", {
  pe <- PhysioExperiment(
    list(raw = matrix(character(), nrow = 0, ncol = 1)),
    rowData = S4Vectors::DataFrame(time_from_t0 = numeric()))
  expect_identical(SummarizedExperiment::rowData(pe)$time_from_t0, numeric())
  x <- MultiRatePhysioExperiment(markers = pe)
  expect_true(methods::validObject(x))
  expect_true(hasMeasuredTimes(x, "markers"))
  expect_identical(streamTimeIndex(x, "markers"), numeric())
  expect_identical(streamRates(x), c(markers = NA_real_))
})

test_that("regular signals and irregular markers retain their own timing", {
  signal <- PhysioExperiment(list(raw = matrix(1:100)), samplingRate = 100)
  markers <- PhysioExperiment(
    list(raw = matrix(c("open", "close"))),
    rowData = S4Vectors::DataFrame(xdf_time = c(0.145, 0.775)))
  x <- MultiRatePhysioExperiment(signal = signal, markers = markers)
  expect_identical(streamRates(x), c(signal = 100, markers = NA_real_))
  expect_identical(commonClock(x)$reference_rate, 100)
  expect_identical(streamTimeIndex(x, "markers"), c(0.145, 0.775))
  proposed <- alignment(x)
  proposed$samplingRate[2] <- 100
  expect_error(alignment(x) <- proposed, "disagrees.*markers")
  expect_error(resampleToCommon(x, rate = 50), "no nominal sampling rate: markers")
  expect_error(alignStreams(x), "no nominal sampling rate: markers")
})

test_that("unknown sampling rates require complete explicit numeric times", {
  for (n in c(0L, 2L)) {
    pe <- PhysioExperiment(list(raw = matrix(seq_len(n), nrow = n, ncol = 1)))
    expect_error(MultiPhysioExperiment(sensor = pe), "complete numeric timestamps")
  }
  for (bad in list(c(0, NA_real_), c(0, Inf), c(0, NaN), c("0", "1"))) {
    pe <- PhysioExperiment(list(raw = matrix(1:2)), rowData =
      S4Vectors::DataFrame(time_from_t0 = bad, xdf_time = c(0, 1)))
    expect_error(MultiPhysioExperiment(sensor = pe), "complete numeric timestamps")
  }
  for (bad_rate in c(NaN, Inf)) {
    pe <- PhysioExperiment(list(raw = matrix(1:2)), samplingRate = bad_rate,
                           rowData = S4Vectors::DataFrame(time_seconds = c(0, 1)))
    expect_error(MultiPhysioExperiment(sensor = pe), "sampling rates must be")
  }
})
