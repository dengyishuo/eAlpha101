#' Add Alpha 044 Factor
#'
#' @title Add Alpha 044 Factor
#'
#' @description Computes Alpha 044 as the negative rolling 5-day correlation
#'   between high price and the cross-sectional rank of volume, detecting
#'   stocks where high prices and relative volume move in opposite directions.
#'
#' @param mkt_data A long-format panel data frame with columns including date,
#'   code, name, and price/volume columns (open, high, low, close, adjusted,
#'   volume, vwap, returns).
#' @param high_col Character. Name of the high price column. Default is "high".
#' @param volume_col Character. Name of the volume column. Default is "volume".
#'
#' @return A data frame identical to \code{mkt_data} with an additional column
#'   \code{alpha044} containing the computed factor values.
#'
#' @export
#'
#' @importFrom dplyr arrange group_by mutate ungroup select
#' @importFrom tibble as_tibble
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha044(alpha_sim_data)
add_alpha044 <- function(mkt_data,
                         high_col   = "high",
                         volume_col = "volume") {
  res <- mkt_data %>%
    dplyr::arrange(code, date) %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(.rk_v44 = cs_rank(.data[[volume_col]])) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(alpha044 = -1 * correlation(.data[[high_col]], .rk_v44, 5)) %>%
    dplyr::ungroup() %>%
    dplyr::select(-.rk_v44)

  tibble::as_tibble(res)
}
