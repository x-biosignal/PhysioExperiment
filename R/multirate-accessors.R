# Per-assay sampling-rate tags on a single PhysioExperiment.
#
# These are the lightweight representation for the common case where several
# assays of one object were produced at different rates (e.g. a raw assay and a
# decimated one). When streams genuinely differ in length/duration, the
# canonical representation is the MultiRatePhysioExperiment container
# (see [MultiRatePhysioExperiment]); assaySamplingRates() bridges the two by
# recording per-assay rates in metadata without changing the object's shape.

#' Per-assay sampling rates
#'
#' Returns the sampling rate associated with each assay of a
#' \code{PhysioExperiment}. Rates are matched by name in current assay order.
#' Untagged assays inherit the object's current \code{\link{samplingRate}}.
#'
#' For genuinely multi-rate acquisitions (streams of different length) prefer the
#' \code{\link{MultiRatePhysioExperiment}} container; \code{assaySamplingRates()}
#' is the lightweight per-assay tag for single-object, equal-length assays.
#'
#' @param x A \code{PhysioExperiment} object.
#' @return A named numeric vector of sampling rates (Hz), one per assay.
#' @references Crochiere, R. E. & Rabiner, L. R. (1983). Multirate Digital
#'   Signal Processing. Prentice Hall.
#' @seealso \code{\link{setAssaySamplingRate}},
#'   \code{\link{MultiRatePhysioExperiment}}
#' @export
#' @examples
#' pe <- PhysioExperiment(
#'   S4Vectors::SimpleList(raw = matrix(rnorm(20), 10, 2)), samplingRate = 100)
#' assaySamplingRates(pe)
assaySamplingRates <- function(x) {
  stopifnot(methods::is(x, "PhysioExperiment"))
  assays <- SummarizedExperiment::assayNames(x)
  tags <- S4Vectors::metadata(x)$assay_sampling_rates
  rates <- rep(samplingRate(x), length(assays))
  names(rates) <- assays
  tagged <- assays %in% names(tags)
  if (any(tagged)) rates[tagged] <- tags[assays[tagged]]
  rates
}

#' Set the sampling rate of a specific assay
#'
#' Records a per-assay sampling rate in the object's metadata; useful after an
#' assay has been resampled to a rate different from the main one.
#'
#' @param x A \code{PhysioExperiment} object.
#' @param assay_name Name of the assay.
#' @param rate One finite, positive sampling rate for the assay in Hz.
#' @return The \code{PhysioExperiment} with updated per-assay rate metadata.
#' @seealso \code{\link{assaySamplingRates}},
#'   \code{\link{MultiRatePhysioExperiment}}
#' @export
#' @examples
#' pe <- PhysioExperiment(
#'   S4Vectors::SimpleList(raw = matrix(rnorm(20), 10, 2),
#'                         decimated = matrix(rnorm(20), 10, 2)),
#'   samplingRate = 100)
#' pe <- setAssaySamplingRate(pe, "decimated", 50)
#' assaySamplingRates(pe)
setAssaySamplingRate <- function(x, assay_name, rate) {
  stopifnot(methods::is(x, "PhysioExperiment"))
  if (!is.character(assay_name) || length(assay_name) != 1L ||
      is.na(assay_name) || !nzchar(assay_name)) {
    stop("assay_name must be a single non-empty name", call. = FALSE)
  }
  assays <- SummarizedExperiment::assayNames(x)
  if (sum(assays == assay_name, na.rm = TRUE) > 1L) {
    stop("Sampling rate requires a unique assay name", call. = FALSE)
  }
  if (!assay_name %in% assays) {
    stop("Assay not found: ", assay_name, call. = FALSE)
  }
  if (!is.numeric(rate) || length(rate) != 1L || !is.finite(rate) || rate <= 0) {
    stop("rate must be a single finite positive number", call. = FALSE)
  }
  meta <- S4Vectors::metadata(x)
  rates <- meta$assay_sampling_rates
  # Keep only explicit tags. Previously saved named vectors remain readable.
  if (is.null(rates)) rates <- numeric()
  rates <- rates[names(rates) %in% assays]
  rates[[assay_name]] <- rate
  meta$assay_sampling_rates <- rates
  S4Vectors::metadata(x) <- meta
  x
}

# For operations defined on the first assay, including the elapsed time axis.
.defaultAssayRate <- function(x) {
  key <- defaultAssay(x)
  if (is.na(key)) samplingRate(x) else assaySamplingRates(x)[[key]]
}

#' Propagate the sampling rate of a derived assay
#'
#' For operations that keep the same sample grid, copy the explicit sampling
#' rate tag of the input to each output. If the input uses the object's main
#' rate, the outputs inherit it too, even when overwriting a tagged assay.
#' Use \code{\link{setAssaySamplingRate}} for a changed sample grid.
#'
#' @param x A \code{PhysioExperiment} containing the input and output assays.
#' @param from One input assay name or index.
#' @param to One or more output assay names or indices.
#' @return The updated \code{PhysioExperiment}.
#' @seealso \code{\link{assaySamplingRates}}
#' @export
#' @examples
#' a <- matrix(seq_len(10), ncol = 1)
#' pe <- PhysioExperiment(assays = list(raw = a, scaled = 2 * a), samplingRate = 200)
#' pe <- setAssaySamplingRate(pe, "raw", 100)
#' pe <- inheritAssaySamplingRate(pe, "raw", "scaled")
#' assaySamplingRates(pe)
inheritAssaySamplingRate <- function(x, from, to) {
  stopifnot(methods::is(x, "PhysioExperiment"))
  assays <- SummarizedExperiment::assayNames(x)
  resolve <- function(keys) {
    if (is.numeric(keys) && all(is.finite(keys)) && all(keys == floor(keys)) &&
        all(keys >= 1 & keys <= length(assays))) keys <- assays[keys]
    if (!is.character(keys) || !length(keys) || anyNA(keys) ||
        any(!nzchar(keys)) || !all(keys %in% assays)) {
      stop("Expected existing assay names or indices", call. = FALSE)
    }
    if (any(keys %in% assays[duplicated(assays)])) {
      stop("Sampling rate requires a unique assay name", call. = FALSE)
    }
    keys
  }
  from <- resolve(from)
  if (length(from) != 1L) stop("Select a single input assay", call. = FALSE)
  to <- unique(resolve(to))
  meta <- S4Vectors::metadata(x)
  tags <- meta$assay_sampling_rates
  if (is.null(tags)) return(x)
  if (from %in% names(tags)) {
    tags[to] <- tags[[from]]
  } else {
    tags <- tags[!names(tags) %in% to]
  }
  meta$assay_sampling_rates <- if (length(tags)) tags else NULL
  S4Vectors::metadata(x) <- meta
  x
}
