#' Rolling sum
#'
#' @inheritParams ts_rank
#' @export
ts_sum <- function(x, d) {
  d <- floor(d)
  if (d <= 1) {
    return(rep(NA_real_, length(x)))
  }
  data.table::frollapply(x,
    N = d, FUN = function(w) sum(w, na.rm = TRUE),
    fill = NA, align = "right"
  )
}
