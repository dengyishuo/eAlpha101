#' Argmax: position of the rolling maximum
#'
#' For each time point, returns how many days ago the maximum occurred within
#' the trailing `d` days. The current day is position 0, yesterday is 1, etc.
#'
#' @param x numeric vector
#' @param d window length (integer)
#' @return Numeric vector: the lag (in days) of the maximum value in the window.
#'   If there are ties, the earliest (most distant) maximum is reported.
#' @export
ts_argmax <- function(x, d) {
  d <- floor(d)
  if (d <= 1) {
    return(rep(NA_real_, length(x)))
  }
  n <- length(x)
  idx <- seq_len(n)
  res <- data.table::frollapply(idx, n = d, FUN = function(i) {
    w <- x[i]
    if (all(is.na(w))) {
      return(NA_integer_)
    }
    d - which.max(w)
  }, fill = NA, align = "right")
  as.numeric(res)
}
