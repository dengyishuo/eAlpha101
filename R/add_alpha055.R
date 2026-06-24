#' Add Alpha 055 Factor
#'
#' @title Add Alpha 055 Factor
#'
#' @description Computes Alpha 055 as the negative 6-day rolling correlation
#'   between the cross-sectional rank of a normalised close position within the
#'   12-day high-low range and the cross-sectional rank of volume, identifying
#'   stocks where relative price position and relative volume diverge.
#'
#' @param mkt_data A long-format panel data frame with columns including date,
#'   code, name, and price/volume columns (open, high, low, close, adjusted,
#'   volume, vwap, returns).
#' @param high_col Character. Name of the high price column. Default is "high".
#' @param close_col Character. Name of the close price column. Default is "close".
#' @param low_col Character. Name of the low price column. Default is "low".
#' @param volume_col Character. Name of the volume column. Default is "volume".
#'
#' @return A data frame identical to \code{mkt_data} with an additional column
#'   \code{alpha055} containing the computed factor values.
#'
#' @export
#'
#' @importFrom dplyr arrange group_by mutate ungroup select if_else
#' @importFrom tibble as_tibble
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha055(alpha_sim_data)
add_alpha055 <- function(mkt_data,
                         high_col   = "high",
                         close_col  = "close",
                         low_col    = "low",
                         volume_col = "volume") {
  res <- mkt_data %>%
    dplyr::arrange(code, date) %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(
      .mn_l12  = ts_min(.data[[low_col]], 12),
      .mx_h12  = ts_max(.data[[high_col]], 12),
      .denom55 = dplyr::if_else(
        abs(.mx_h12 - .mn_l12) < 1e-8,
        1e-8,
        .mx_h12 - .mn_l12
      ),
      .inner55 = (.data[[close_col]] - .mn_l12) / .denom55
    ) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(
      .rk_in55 = cs_rank(.inner55),
      .rk_v55  = cs_rank(.data[[volume_col]])
    ) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(alpha055 = -1 * correlation(.rk_in55, .rk_v55, 6)) %>%
    dplyr::ungroup() %>%
    dplyr::select(-.mn_l12, -.mx_h12, -.denom55, -.inner55, -.rk_in55, -.rk_v55)

  tibble::as_tibble(res)
}
