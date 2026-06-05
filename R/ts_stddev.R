#' Rolling standard deviation
#'
#' @inheritParams ts_rank
#' @export
ts_stddev <- function(x, d) {
  d <- floor(d)
  if (d <= 1) {
    return(rep(NA_real_, length(x)))
  }
  n <- length(x)
  idx <- seq_len(n)
  data.table::frollapply(idx, n = d, FUN = function(i) {
    w <- x[i]
    if (sum(!is.na(w)) < 2) {
      return(NA_real_)
    }
    stats::sd(w, na.rm = TRUE)
  }, fill = NA, align = "right")
}
