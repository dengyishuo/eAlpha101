#' @title Add Alpha 034 Factor
#'
#' @description Computes Alpha 034 as the cross-sectional rank of two minus
#'   the sum of the rank of the ratio of 2-day to 5-day return standard
#'   deviation and the rank of 1-day close change, combining short-term
#'   volatility relative to medium-term volatility with price momentum to
#'   identify mean-reverting stocks.
#'
#' @param mkt_data A data frame or tibble containing panel market data with
#'   columns: date, code, name, open, high, low, close, volume, vwap, returns.
#' @param close_col Character. Name of the close price column. Default is "close".
#' @param returns_col Character. Name of the returns column. Default is "returns".
#' @param append Logical. If TRUE (default), appends the alpha column to
#'   mkt_data. If FALSE, returns only date, code, name, and alpha034.
#' @param output Character. One of "tibble" (default) or "data.frame".
#'
#' @return A tibble or data frame with an added column alpha034. When
#'   append = FALSE, only date, code, name, and alpha034 are returned.
#'
#' @export
#'
#' @importFrom dplyr arrange group_by mutate ungroup select if_else
#' @importFrom tibble as_tibble
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha034(alpha_sim_data)
add_alpha034 <- function(mkt_data,
                          close_col   = "close",
                          returns_col = "returns",
                          append      = TRUE,
                          output      = c("tibble", "data.frame")) {
  output <- match.arg(output)

  res <- mkt_data %>%
    dplyr::arrange(code, date) %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(
      .std2    = ts_stddev(.data[[returns_col]], 2),
      .std5    = ts_stddev(.data[[returns_col]], 5),
      .ratio34 = dplyr::if_else(.std5 == 0, 1, .std2 / .std5),
      .d1_c    = delta(.data[[close_col]], 1)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(
      .rk34a   = cs_rank(.ratio34),
      .rk34b   = cs_rank(.d1_c),
      alpha034 = cs_rank(2 - .rk34a - .rk34b)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(-.std2, -.std5, -.ratio34, -.d1_c, -.rk34a, -.rk34b)

  if (!append) res <- res %>% dplyr::select(date, code, name, alpha034)
  if (output == "data.frame") as.data.frame(res) else tibble::as_tibble(res)
}
