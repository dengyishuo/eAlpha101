#' Add Alpha 057 Factor
#'
#' @title Add Alpha 057 Factor
#'
#' @description Computes Alpha 057 as the negative ratio of the close-minus-vwap
#'   spread to the 2-day linear decay of the cross-sectional rank of the 30-day
#'   argmax of close prices, combining intraday price dislocation with a
#'   momentum-recency signal.
#'
#' @param mkt_data A long-format panel data frame with columns including date,
#'   code, name, and price/volume columns (open, high, low, close, adjusted,
#'   volume, vwap, returns).
#' @param close_col Character. Name of the close price column. Default is "close".
#' @param vwap_col Character. Name of the volume-weighted average price column.
#'   Default is "vwap".
#'
#' @return A data frame identical to \code{mkt_data} with an additional column
#'   \code{alpha057} containing the computed factor values.
#'
#' @export
#'
#' @importFrom dplyr arrange group_by mutate ungroup select
#' @importFrom tibble as_tibble
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha057(alpha_sim_data)
add_alpha057 <- function(mkt_data,
                         close_col = "close",
                         vwap_col  = "vwap") {
  res <- mkt_data %>%
    dplyr::arrange(code, date) %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(.arg30 = ts_argmax(.data[[close_col]], 30)) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(.rk_arg30 = cs_rank(.arg30)) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(
      .dl57    = decay_linear(.rk_arg30, 2),
      .cv_diff = .data[[close_col]] - .data[[vwap_col]],
      alpha057 = -1 * .cv_diff / .dl57
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(-.arg30, -.rk_arg30, -.dl57, -.cv_diff)

  tibble::as_tibble(res)
}
