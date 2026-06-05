#' Rolling correlation
#'
#' Compute the Pearson correlation between `x` and `y` over the trailing `d`
#' observations.
#'
#' @param x Numeric vector.
#' @param y Numeric vector of same length as `x`.
#' @param d Window length (number of days). Non-integer is floored.
#' @return A numeric vector of the same length as `x`, with NAs where insufficient
#'   data exist.
#' @export
correlation <- function(x, y, d) {
  d <- floor(d)
  if (d < 2) {
    return(rep(NA_real_, length(x)))
  }
  zoo::rollapply(
    cbind(x, y),
    width = d,
    FUN = function(w) {
      suppressWarnings(stats::cor(w[, 1], w[, 2], use = "pairwise.complete.obs"))
    },
    by.column = FALSE,
    fill = NA,
    align = "right"
  )
}
