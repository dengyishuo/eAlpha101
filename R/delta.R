#' Difference (delta) operator
#'
#' Compute `x[t] - x[t-d]`.
#'
#' @param x A numeric vector.
#' @param d Integer number of periods to difference (non-integer is floored).
#' @return A numeric vector of the same length as `x`.
#' @export
delta <- function(x, d) {
  d <- floor(d)
  x - delay(x, d)
}
