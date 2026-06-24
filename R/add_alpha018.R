#' Add Alpha018 Factor
#'
#' @title Add Alpha018 Factor
#'
#' @description
#' Computes WorldQuant Alpha101 Alpha018:
#' \code{-1 * rank((stddev(abs(close - open), 5) + (close - open)) +
#' correlation(close, open, 10))}.
#' Penalizes stocks with high intraday volatility and positive close-open spread
#' correlated with open price.
#'
#' @param mkt_data A long-format panel data frame or tibble with columns
#'   \code{date}, \code{code}, \code{name}, and required price/volume columns.
#' @param close_col Name of the close price column (default \code{"close"}).
#' @param open_col Name of the open price column (default \code{"open"}).
#' @param append Logical. If \code{TRUE}, append the alpha column to the input
#'   data. If \code{FALSE}, return only \code{date}, \code{code}, \code{name},
#'   and the alpha column.
#' @param output Output type: \code{"tibble"} or \code{"data.frame"}.
#'
#' @return A tibble or data frame with an additional column \code{alpha018}.
#'
#' @export
#'
#' @importFrom dplyr arrange group_by mutate ungroup select
#' @importFrom tibble as_tibble
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha018(alpha_sim_data)
add_alpha018 <- function(mkt_data,
                         close_col = "close",
                         open_col  = "open",
                         append    = TRUE,
                         output    = c("tibble", "data.frame")) {
  output <- match.arg(output)

  res <- mkt_data %>%
    dplyr::arrange(code, date) %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(
      .co_diff = .data[[close_col]] - .data[[open_col]],
      .std5    = ts_stddev(abs(.co_diff), 5),
      .corr18  = correlation(.data[[close_col]], .data[[open_col]], 10),
      .inner18 = .std5 + .co_diff + .corr18
    ) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(alpha018 = -1 * cs_rank(.inner18)) %>%
    dplyr::ungroup() %>%
    dplyr::select(-.co_diff, -.std5, -.corr18, -.inner18)

  if (!append) res <- res %>% dplyr::select(date, code, name, alpha018)
  if (output == "data.frame") as.data.frame(res) else tibble::as_tibble(res)
}
