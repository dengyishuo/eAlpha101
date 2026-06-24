#' Time-series rank
#'
#' Compute the percentile rank of the current observation within the trailing `d` observations.
#' Values are in \[0,1\].
#'
#' @param x numeric vector
#' @param d window length (integer)
#' @return numeric vector of same length
#' @export
ts_rank <- function(x, d) {
  d <- floor(d)
  if (d <= 1) {
    return(rep(NA_real_, length(x)))
  }
  zoo::rollapply(x, width = d, FUN = function(w) {
    (rank(w, ties.method = "average", na.last = "keep")[d] - 1) / (d - 1)
  }, fill = NA, align = "right")
}
