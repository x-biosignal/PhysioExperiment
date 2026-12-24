test_that("only explicitly tagged assays keep a fixed sampling rate", {
  a <- matrix(seq_len(24), 12, 2)
  x <- PhysioExperiment(S4Vectors::SimpleList(raw = a, slow = a), samplingRate = 256)
  x <- setAssaySamplingRate(x, "slow", 128)
  samplingRate(x) <- 512
  expect_equal(assaySamplingRates(x), c(raw = 512, slow = 128))
  SummarizedExperiment::assays(x) <- S4Vectors::SimpleList(slow = a, new = a, raw = a)
  expect_equal(assaySamplingRates(x), c(slow = 128, new = 512, raw = 512))
  SummarizedExperiment::assays(x) <- S4Vectors::SimpleList(raw = a, new = a)
  expect_equal(assaySamplingRates(x), c(raw = 512, new = 512))
  S4Vectors::metadata(x)$assay_sampling_rates <- c(new = 50, raw = 100)
  expect_equal(assaySamplingRates(x), c(raw = 100, new = 50))
  for (rate in list(NA_real_, Inf, 0, -1, c(1, 2), "50", NULL)) {
    expect_error(setAssaySamplingRate(x, "raw", rate), "finite positive")
  }
  for (key in list(NA_character_, "", c("new", "raw"), 1, NULL)) {
    expect_error(setAssaySamplingRate(x, key, 100), "non-empty")
  }
})

test_that("default-assay rate defines the time axis, duration and time windows", {
  x <- PhysioExperiment(assays = list(raw = matrix(seq_len(1000))), samplingRate = 200)
  x <- setAssaySamplingRate(x, "raw", 100)
  expect_equal(timeIndex(x), (0:999) / 100)
  expect_equal(duration(x), 10)
  expect_equal(as.numeric(SummarizedExperiment::assay(extractWindow(x, 1, 2))), 101:201)
})

test_that("a derived assay follows its source across replacement and recalibration", {
  a <- matrix(1:10)
  x <- PhysioExperiment(assays = list(raw = a, slow = a, b = a, c = a), samplingRate = 500)
  x <- setAssaySamplingRate(x, "slow", 100)
  y <- inheritAssaySamplingRate(x, 2L, 3:4)
  expect_equal(assaySamplingRates(y), c(raw = 500, slow = 100, b = 100, c = 100))
  z <- inheritAssaySamplingRate(y, "raw", c("b", "c"))
  samplingRate(z) <- 200
  expect_equal(assaySamplingRates(z), c(raw = 200, slow = 100, b = 200, c = 200))
  expect_equal(assaySamplingRates(x), c(raw = 500, slow = 100, b = 500, c = 500))
  expect_error(inheritAssaySamplingRate(x, 1:2, "b"), "single")
  expect_error(inheritAssaySamplingRate(x, "raw", c("b", "absent")), "existing")
  expect_error(inheritAssaySamplingRate(x, -1, "b"), "existing")
})

test_that("ambiguous assay names are rejected before assigning rates", {
  a <- matrix(1:10)
  x <- PhysioExperiment(assays = list(a = a, a = a), samplingRate = 100)
  expect_error(setAssaySamplingRate(x, "a", 200), "unique")
  expect_error(inheritAssaySamplingRate(x, 1L, 2L), "unique")
})
