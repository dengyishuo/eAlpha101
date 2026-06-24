#' @title Add Alpha 032 Factor
#'
#' @description Computes Alpha 032 as the sum of the cross-sectionally scaled
#'   difference between the 7-day simple moving average of close and close
#'   itself, plus 20 times the cross-sectionally scaled 230-day rolling
#'   correlation between vwap and the 5-day lagged close, capturing both
#'   short-term mean reversion and long-term price-vwap momentum.
#'
#' @param mkt_data A data frame or tibble containing panel market data with
#'   columns: date, code, name, open, high, low, close, volume, vwap, returns.
#' @param close_col Character. Name of the close price column. Default is "close".
#' @param vwap_col Character. Name of the vwap column. Default is "vwap".
#' @param append Logical. If TRUE (default), appends the alpha column to
#'   mkt_data. If FALSE, returns only date, code, name, and alpha032.
#' @param output Character. One of "tibble" (default) or "data.frame".
#'
#' @return A tibble or data frame with an added column alpha032. When
#'   append = FALSE, only date, code, name, and alpha032 are returned.
#'
#' @export
#'
#' @importFrom dplyr arrange group_by mutate ungroup select
#' @importFrom tibble as_tibble
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha032(alpha_sim_data)
add_alpha032 <- function(mkt_data,
                          close_col = "close",
                          vwap_col  = "vwap",
                          append    = TRUE,
                          output    = c("tibble", "data.frame")) {
  output <- match.arg(output)

  res <- mkt_data %>%
    dplyr::arrange(code, date) %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(
      .sma7_32  = ts_sum(.data[[close_col]], 7) / 7,
      .inner32a = .sma7_32 - .data[[close_col]],
      .d_close5 = delay(.data[[close_col]], 5),
      .corr32   = correlation(.data[[vwap_col]], .d_close5, 230)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(
      alpha032 = scale_alpha(.inner32a) + 20 * scale_alpha(.corr32)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(-.sma7_32, -.inner32a, -.d_close5, -.corr32)

  if (!append) res <- res %>% dplyr::select(date, code, name, alpha032)
  if (output == "data.frame") as.data.frame(res) else tibble::as_tibble(res)
}
