#' @title Add Alpha 028 Factor
#'
#' @description Computes Alpha 028 by scaling the sum of the 5-day rolling
#'   correlation between the 20-day average volume and low price, plus the
#'   midpoint of high and low minus close, combining volume-price relationship
#'   with intraday reversal into a cross-sectionally scaled signal.
#'
#' @param mkt_data A data frame or tibble containing panel market data with
#'   columns: date, code, name, open, high, low, close, volume, vwap, returns.
#' @param close_col Character. Name of the close price column. Default is "close".
#' @param high_col Character. Name of the high price column. Default is "high".
#' @param low_col Character. Name of the low price column. Default is "low".
#' @param volume_col Character. Name of the volume column. Default is "volume".
#' @param append Logical. If TRUE (default), appends the alpha column to
#'   mkt_data. If FALSE, returns only date, code, name, and alpha028.
#' @param output Character. One of "tibble" (default) or "data.frame".
#'
#' @return A tibble or data frame with an added column alpha028. When
#'   append = FALSE, only date, code, name, and alpha028 are returned.
#'
#' @export
#'
#' @importFrom dplyr arrange group_by mutate ungroup select
#' @importFrom tibble as_tibble
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha028(alpha_sim_data)
add_alpha028 <- function(mkt_data,
                          close_col  = "close",
                          high_col   = "high",
                          low_col    = "low",
                          volume_col = "volume",
                          append     = TRUE,
                          output     = c("tibble", "data.frame")) {
  output <- match.arg(output)

  res <- mkt_data %>%
    dplyr::arrange(code, date) %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(
      .adv20   = ts_sum(.data[[volume_col]], 20) / 20,
      .corr28  = correlation(.adv20, .data[[low_col]], 5),
      .inner28 = .corr28 + (.data[[high_col]] + .data[[low_col]]) / 2 - .data[[close_col]]
    ) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(alpha028 = scale_alpha(.inner28)) %>%
    dplyr::ungroup() %>%
    dplyr::select(-.adv20, -.corr28, -.inner28)

  if (!append) res <- res %>% dplyr::select(date, code, name, alpha028)
  if (output == "data.frame") as.data.frame(res) else tibble::as_tibble(res)
}
