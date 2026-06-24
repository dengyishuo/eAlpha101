#' Add Alpha 050 Factor
#'
#' @title Add Alpha 050 Factor
#'
#' @description Computes Alpha 050 as the negative 5-day time-series maximum of
#'   the cross-sectional rank of the 5-day rolling correlation between ranked
#'   volume and ranked vwap, penalising stocks with persistently high
#'   volume-price co-movement.
#'
#' @param mkt_data A long-format panel data frame with columns including date,
#'   code, name, and price/volume columns (open, high, low, close, adjusted,
#'   volume, vwap, returns).
#' @param volume_col Character. Name of the volume column. Default is "volume".
#' @param vwap_col Character. Name of the volume-weighted average price column.
#'   Default is "vwap".
#'
#' @return A data frame identical to \code{mkt_data} with an additional column
#'   \code{alpha050} containing the computed factor values.
#'
#' @export
#'
#' @importFrom dplyr arrange group_by mutate ungroup select
#' @importFrom tibble as_tibble
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha050(alpha_sim_data)
add_alpha050 <- function(mkt_data,
                         volume_col = "volume",
                         vwap_col   = "vwap") {
  res <- mkt_data %>%
    dplyr::arrange(code, date) %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(
      .rk_v50  = cs_rank(.data[[volume_col]]),
      .rk_vw50 = cs_rank(.data[[vwap_col]])
    ) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(.corr50 = correlation(.rk_v50, .rk_vw50, 5)) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(.rk_corr50 = cs_rank(.corr50)) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(alpha050 = -1 * ts_max(.rk_corr50, 5)) %>%
    dplyr::ungroup() %>%
    dplyr::select(-.rk_v50, -.rk_vw50, -.corr50, -.rk_corr50)

  tibble::as_tibble(res)
}
