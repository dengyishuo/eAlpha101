#' Scale to absolute sum
#'
#' Rescale `x` so that `sum(abs(x)) = a`. This is the `scale` operator used in
#' the WorldQuant formulas (not to be confused with `base::scale`).
#'
#' @param x Numeric vector.
#' @param a Target sum of absolute values (default 1).
#' @return A numeric vector of the same length as `x`, rescaled.
#' @export
scale_alpha <- function(x, a = 1) {
  s <- sum(abs(x), na.rm = TRUE)
  if (s == 0 || is.na(s)) {
    return(x)
  }
  x * a / s
}
