#' Signed power
#'
#' Compute `sign(x) * |x|^a`. For integer `a` this is the standard power,
#' but negative values are allowed.
#'
#' @param x Numeric vector.
#' @param a Exponent (numeric, can be fractional).
#' @return Numeric vector with signed power transformation.
#' @export
signed_power <- function(x, a) {
  sign(x) * (abs(x)^a)
}
