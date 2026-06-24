#' Add Alpha 047 Factor
#'
#' @title Add Alpha 047 Factor
#'
#' @description Computes Alpha 047 by scaling the cross-sectional rank of
#'   inverse close by relative volume, multiplying by the high-to-range ratio
#'   weighted by rank of high-close spread, and subtracting the rank of recent
#'   vwap change, combining value, liquidity, and momentum signals.
#'
#' @param mkt_data A long-format panel data frame with columns including date,
#'   code, name, and price/volume columns (open, high, low, close, adjusted,
#'   volume, vwap, returns).
#' @param high_col Character. Name of the high price column. Default is "high".
#' @param close_col Character. Name of the close price column. Default is "close".
#' @param volume_col Character. Name of the volume column. Default is "volume".
#' @param vwap_col Character. Name of the volume-weighted average price column.
#'   Default is "vwap".
#'
#' @return A data frame identical to \code{mkt_data} with an additional column
#'   \code{alpha047} containing the computed factor values.
#'
#' @export
#'
#' @importFrom dplyr arrange group_by mutate ungroup select
#' @importFrom tibble as_tibble
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha047(alpha_sim_data)
add_alpha047 <- function(mkt_data,
                         high_col   = "high",
                         close_col  = "close",
                         volume_col = "volume",
                         vwap_col   = "vwap") {
  res <- mkt_data %>%
    dplyr::arrange(code, date) %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(
      .adv20    = ts_sum(.data[[volume_col]], 20) / 20,
      .hc_diff  = .data[[high_col]] - .data[[close_col]],
      .sh5      = ts_sum(.data[[high_col]], 5) / 5,
      .dv_vwap5 = delay(.data[[vwap_col]], 5)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(
      .rk_inv_c = cs_rank(1 / .data[[close_col]]),
      .rk_hc    = cs_rank(.hc_diff),
      .rk_dvw   = cs_rank(.data[[vwap_col]] - .dv_vwap5),
      alpha047  = (.rk_inv_c * .data[[volume_col]] / .adv20) *
                  (.data[[high_col]] * .rk_hc / .sh5) - .rk_dvw
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(-.adv20, -.hc_diff, -.sh5, -.dv_vwap5, -.rk_inv_c, -.rk_hc, -.rk_dvw)

  tibble::as_tibble(res)
}
