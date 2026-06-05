#' Add Alpha #002 Factor
#'
#' Formula:
#'   -1 * correlation(rank(delta(log(volume), 2)), rank((close - open) / open), 6)
#'
#' @param data A data frame with columns: code, date, volume, close, open.
#' @param volume_col Name of volume column (default "volume").
#' @param close_col Name of close price column (default "close").
#' @param open_col Name of open price column (default "open").
#' @param append If TRUE, append alpha column; if FALSE, return code, date, alpha.
#' @param output Output type: "tibble" or "data.frame".
#' @return A data frame or tibble with an additional column `alpha002`.
#' @export
#'
#' @examples
#' \dontrun{
#' df <- data.frame(
#'   code = rep(c("A", "B"), each = 100),
#'   date = rep(seq.Date(Sys.Date() - 99, Sys.Date(), by = "day"), 2),
#'   volume = rnorm(200, 1e6, 2e5),
#'   close = rnorm(200, 100, 10),
#'   open = rnorm(200, 100, 10)
#' )
#' df <- add_alpha002(df, append = TRUE)
#' head(df)
#' }
add_alpha002 <- function(data,
                         volume_col = "volume",
                         close_col = "close",
                         open_col = "open",
                         append = TRUE,
                         output = c("tibble", "data.frame")) {
  output <- match.arg(output)

  cs_rank <- function(x) {
    r <- data.table::frank(x, ties.method = "average", na.last = "keep")
    r / sum(!is.na(r))
  }
  delta <- function(x, d) {
    d <- floor(d)
    if (d == 0) {
      return(x)
    }
    c(rep(NA_real_, d), utils::head(x, -d))
  }
  correlation <- function(x, y, d) {
    d <- floor(d)
    if (d < 2) {
      return(rep(NA_real_, length(x)))
    }
    runner::runner(cbind(x, y), k = d, f = function(w) {
      if (nrow(w) < d) {
        return(NA_real_)
      }
      cor(w[, 1], w[, 2], use = "pairwise.complete.obs")
    }, na_pad = TRUE)
  }

  res <- data %>%
    dplyr::arrange(code, date) %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(
      rank_vol_delta = cs_rank(delta(log(.data[[volume_col]]), 2)),
      rank_ret = cs_rank((.data[[close_col]] - .data[[open_col]]) / .data[[open_col]])
    ) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(alpha002 = -1 * correlation(rank_vol_delta, rank_ret, 6)) %>%
    dplyr::ungroup() %>%
    dplyr::select(-rank_vol_delta, -rank_ret)

  if (!append) res <- res %>% dplyr::select(code, date, alpha002)
  if (output == "data.frame") as.data.frame(res) else tibble::as_tibble(res)
}
