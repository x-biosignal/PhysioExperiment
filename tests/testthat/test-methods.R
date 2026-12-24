library(testthat)
library(PhysioExperiment)

make_test_obj <- function() {
  # Array is (time x channels x samples) = (100 x 5 x 2)
  assays <- S4Vectors::SimpleList(raw = array(rnorm(1000), dim = c(100, 5, 2)))
  # rowData must have 100 rows (matching dim[1] = time points)
  rowData <- S4Vectors::DataFrame(time_idx = seq_len(100))
  # colData must have 5 rows (matching dim[2] = channels)
  colData <- S4Vectors::DataFrame(label = paste0("Ch", 1:5))
  PhysioExperiment(assays, rowData, colData, samplingRate = 100)
}

test_that("show method works", {
  x <- make_test_obj()
  expect_output(show(x), "PhysioExperiment")
  expect_output(show(x), "samplingRate")
})

test_that("length returns time points", {
  x <- make_test_obj()
  expect_equal(length(x), 100)
})

test_that("row count does not depend on assay names during construction", {
  for (signal in list(matrix(1:12, 6L, 2L), array(1:24, c(6L, 2L, 2L)))) {
    x <- PhysioExperiment(assays = S4Vectors::SimpleList(signal),
                          rowData = S4Vectors::DataFrame(time_idx = seq_len(6L)),
                          samplingRate = 100)
    expect_identical(length(x), 6L)
    expect_true(methods::validObject(x))
    expect_identical(.physio_dim(x, rectangular = TRUE), c(6L, 2L))
    names(SummarizedExperiment::assays(x)) <- "aligned"
    expect_identical(length(x), 6L)
    expect_identical(SummarizedExperiment::assay(x, "aligned"), signal)
  }
  expect_identical(length(PhysioExperiment()), 0L)
})

test_that("container dimensions respect rectangular validity and preserve assay axes", {
  x <- make_test_obj()
  rectangular <- getRversion() >= "4.7.0"
  full <- c(100L, 5L, 2L)
  expect_true(methods::validObject(x))
  expect_identical(dim(x), if (rectangular) full[1:2] else full)
  expect_identical(.physio_dim(x, rectangular = TRUE), full[1:2])
  expect_identical(.physio_dim(x, rectangular = FALSE), full)
  expect_identical(dim(SummarizedExperiment::assay(x, 1L)), full)

  y <- x[1:5, 2:3]
  expect_true(methods::validObject(y))
  expect_identical(SummarizedExperiment::assay(y, 1L),
                   SummarizedExperiment::assay(x, 1L)[1:5, 2:3, , drop = FALSE])
  selection <- S4Vectors::metadata(y)$provenance[[1L]]$params
  expect_identical(selection$input_dim, full)
  expect_identical(selection$output_dim, c(5L, 2L, 2L))
})

test_that("empty recordings have valid dimensions under both R conventions", {
  empty <- PhysioExperiment()
  expect_true(methods::validObject(empty))
  expect_identical(.physio_dim(empty, rectangular = TRUE), c(0L, 0L))
  expect_null(.physio_dim(empty, rectangular = FALSE))
  expect_identical(dim(empty), if (getRversion() >= "4.7.0") c(0L, 0L) else NULL)
})

test_that("subsetting by time works", {
  x <- make_test_obj()
  y <- x[1:50, ]

  expect_equal(length(y), 50)
  expect_equal(nChannels(y), 5)
})

test_that("subsetting by channels works", {
  x <- make_test_obj()
  y <- x[, 1:3]

  expect_equal(length(y), 100)
  expect_equal(nChannels(y), 3)
})

test_that("subsetting by both dimensions works", {
  x <- make_test_obj()
  y <- x[1:50, 1:3]

  expect_equal(length(y), 50)
  expect_equal(nChannels(y), 3)
})

test_that("extractWindow extracts correct time range", {
  x <- make_test_obj()  # 100 samples at 100 Hz = 1 second
  y <- extractWindow(x, tmin = 0.2, tmax = 0.5)

  # Should be ~30 samples
  expect_true(abs(length(y) - 30) <= 1)
})

test_that("duration returns correct value", {
  x <- make_test_obj()  # 100 samples at 100 Hz
  expect_equal(duration(x), 1)
})

test_that("summary returns statistics", {
  x <- make_test_obj()
  stats <- summary(x)

  expect_s3_class(stats, "data.frame")
  expect_equal(nrow(stats), 5)  # 5 channels
  expect_true(all(c("min", "max", "mean", "sd") %in% names(stats)))
})

test_that("as.data.frame converts correctly", {
  x <- make_test_obj()
  df <- as.data.frame(x)

  expect_s3_class(df, "data.frame")
  expect_true("time" %in% names(df))
  expect_equal(nrow(df), 100)
})

test_that("cbindPhysio combines channels", {
  x <- make_test_obj()
  y <- pickChannels(x, 1:2)
  z <- pickChannels(x, 3:4)

  combined <- cbindPhysio(y, z)
  expect_equal(nChannels(combined), 4)
})

test_that("cbindPhysio checks sampling rate", {
  x <- make_test_obj()
  y <- make_test_obj()
  samplingRate(y) <- 200

  expect_error(cbindPhysio(x, y), "Sampling rates")
})

test_that("rbindPhysio concatenates time", {
  x <- make_test_obj()
  y <- make_test_obj()

  combined <- rbindPhysio(x, y)
  expect_equal(length(combined), 200)
  expect_equal(duration(combined), 2)
})

test_that("rbindPhysio checks channel count", {
  x <- make_test_obj()
  y <- pickChannels(make_test_obj(), 1:3)

  expect_error(rbindPhysio(x, y), "channels")
})
