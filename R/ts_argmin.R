#' Argmin: position of the rolling minimum
#'
#' Similar to `ts_argmax` but for the minimum.
#'
#' @param x numeric vector
#' @param d window length (integer)
#' @export
ts_argmin <- function(x, d) {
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
    d - which.min(w)
  }, fill = NA, align = "right")
  as.numeric(res)
}
