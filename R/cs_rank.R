#' Cross-sectional rank
#'
#' Compute the percentile rank of each element across the cross-section
#' (i.e., within the same time period). Missing values are preserved.
#'
#' @param x A numeric vector.
#' @return Numeric vector of the same length as \code{x}, with values in \eqn{[0,1]}.
#'   NAs are preserved.
#' @export
cs_rank <- function(x) {
  r <- data.table::frank(x, ties.method = "average", na.last = "keep")
  r / sum(!is.na(r))
}
