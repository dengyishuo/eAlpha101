#' Delay (lag) operator
#'
#' Shift a vector by `d` periods. Positive `d` looks back.
#'
#' @param x A numeric vector.
#' @param d Integer number of periods to lag (non-integer is floored).
#' @return A vector of the same length as `x` with the first `d` elements set to NA.
#' @export
delay <- function(x, d) {
  d <- floor(d)
  if (d < 0) stop("d must be non-negative")
  if (d == 0) {
    return(x)
  }
  data.table::shift(x, n = d, fill = NA, type = "lag")
}
