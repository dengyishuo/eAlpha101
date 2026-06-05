#' Rolling maximum
#'
#' @inheritParams ts_rank
#' @export
ts_max <- function(x, d) {
  d <- floor(d)
  if (d <= 1) {
    return(rep(NA_real_, length(x)))
  }
  n <- length(x)
  idx <- seq_len(n)
  data.table::frollapply(idx, n = d, FUN = function(i) {
    w <- x[i]
    if (all(is.na(w))) {
      return(NA_real_)
    }
    max(w, na.rm = TRUE)
  }, fill = NA, align = "right")
}
