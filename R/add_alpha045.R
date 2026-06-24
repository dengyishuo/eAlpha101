#' Add Alpha 045 Factor
#'
#' @title Add Alpha 045 Factor
#'
#' @description Computes Alpha 045 by combining the cross-sectional rank of a
#'   smoothed lagged close, the short-term close-volume correlation, and the
#'   rank of the correlation between short and long-term close sums, capturing
#'   momentum and liquidity interactions.
#'
#' @param mkt_data A long-format panel data frame with columns including date,
#'   code, name, and price/volume columns (open, high, low, close, adjusted,
#'   volume, vwap, returns).
#' @param close_col Character. Name of the close price column. Default is "close".
#' @param volume_col Character. Name of the volume column. Default is "volume".
#'
#' @return A data frame identical to \code{mkt_data} with an additional column
#'   \code{alpha045} containing the computed factor values.
#'
#' @export
#'
#' @importFrom dplyr arrange group_by mutate ungroup select
#' @importFrom tibble as_tibble
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha045(alpha_sim_data)
add_alpha045 <- function(mkt_data,
                         close_col  = "close",
                         volume_col = "volume") {
  res <- mkt_data %>%
    dplyr::arrange(code, date) %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(
      .d_c5    = delay(.data[[close_col]], 5),
      .sma_dc5 = ts_sum(.d_c5, 20) / 20,
      .corr_cv = correlation(.data[[close_col]], .data[[volume_col]], 2),
      .sc5     = ts_sum(.data[[close_col]], 5),
      .sc20    = ts_sum(.data[[close_col]], 20),
      .corr_ss = correlation(.sc5, .sc20, 2)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(
      alpha045 = -1 * cs_rank(.sma_dc5) * .corr_cv * cs_rank(.corr_ss)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(-.d_c5, -.sma_dc5, -.corr_cv, -.sc5, -.sc20, -.corr_ss)

  tibble::as_tibble(res)
}
