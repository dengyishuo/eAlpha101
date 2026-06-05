#' Linearly decaying weighted moving average
#'
#' Weighted average of the trailing `d` observations with weights decreasing
#' linearly: `d, d-1, ..., 1`. The weights are normalized to sum to 1.
#'
#' @param x Numeric vector.
#' @param d Window length (number of days). Non-integer is floored.
#' @return Numeric vector of the same length as `x`, with NAs where insufficient
#'   data exist.
#' @export
decay_linear <- function(x, d) {
  d <- floor(d)
  if (d <= 1) {
    return(x)
  }
  w <- d:1
  w <- w / sum(w)
  n <- length(x)
  idx <- seq_len(n)
  data.table::frollapply(idx, n = d, FUN = function(i) {
    if (length(i) < d) {
      return(NA_real_)
    }
    sum(x[i] * w, na.rm = TRUE)
  }, fill = NA, align = "right")
}
