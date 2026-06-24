#' Add Alpha 052 Factor
#'
#' @title Add Alpha 052 Factor
#'
#' @description Computes Alpha 052 as the product of the negative 5-day change
#'   in the 5-day rolling low, the cross-sectional rank of the long-minus-short
#'   return spread normalised over 220 periods, and the 5-day time-series rank
#'   of volume, identifying stocks with trough-breakout momentum supported by
#'   volume.
#'
#' @param mkt_data A long-format panel data frame with columns including date,
#'   code, name, and price/volume columns (open, high, low, close, adjusted,
#'   volume, vwap, returns).
#' @param low_col Character. Name of the low price column. Default is "low".
#' @param returns_col Character. Name of the returns column. Default is "returns".
#' @param volume_col Character. Name of the volume column. Default is "volume".
#'
#' @return A data frame identical to \code{mkt_data} with an additional column
#'   \code{alpha052} containing the computed factor values.
#'
#' @export
#'
#' @importFrom dplyr arrange group_by mutate ungroup select
#' @importFrom tibble as_tibble
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha052(alpha_sim_data)
add_alpha052 <- function(mkt_data,
                         low_col     = "low",
                         returns_col = "returns",
                         volume_col  = "volume") {
  res <- mkt_data %>%
    dplyr::arrange(code, date) %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(
      .mn_l5   = ts_min(.data[[low_col]], 5),
      .d_mn5   = delta(.mn_l5, 5),
      .sr240   = ts_sum(.data[[returns_col]], 240),
      .sr20    = ts_sum(.data[[returns_col]], 20),
      .ratio52 = (.sr240 - .sr20) / 220,
      .tsr_v5  = ts_rank(.data[[volume_col]], 5)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(
      .rk52    = cs_rank(.ratio52),
      alpha052 = (-1 * .d_mn5) * .rk52 * .tsr_v5
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(-.mn_l5, -.d_mn5, -.sr240, -.sr20, -.ratio52, -.tsr_v5, -.rk52)

  tibble::as_tibble(res)
}
