#' Rolling covariance
#'
#' Compute the covariance between `x` and `y` over the trailing `d` observations.
#'
#' @inheritParams correlation
#' @return A numeric vector of the same length as `x`.
#' @export
covariance <- function(x, y, d) {
  d <- floor(d)
  if (d < 2) {
    return(rep(NA_real_, length(x)))
  }
  n <- length(x)
  idx <- seq_len(n)
  data.table::frollapply(idx, n = d, FUN = function(i) {
    stats::cov(x[i], y[i], use = "pairwise.complete.obs")
  }, fill = NA, align = "right")
}
