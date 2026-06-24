#' Add Alpha 043 Factor
#'
#' @title Add Alpha 043 Factor
#'
#' @description Computes Alpha 043 as the product of the time-series rank of
#'   volume relative to its 20-day average and the time-series rank of the
#'   negative 7-day close price change, combining volume surge with price
#'   momentum reversal signals.
#'
#' @param mkt_data A long-format panel data frame with columns including date,
#'   code, name, and price/volume columns (open, high, low, close, adjusted,
#'   volume, vwap, returns).
#' @param close_col Character. Name of the close price column. Default is "close".
#' @param volume_col Character. Name of the volume column. Default is "volume".
#'
#' @return A data frame identical to \code{mkt_data} with an additional column
#'   \code{alpha043} containing the computed factor values.
#'
#' @export
#'
#' @importFrom dplyr arrange group_by mutate ungroup select
#' @importFrom tibble as_tibble
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha043(alpha_sim_data)
add_alpha043 <- function(mkt_data,
                         close_col  = "close",
                         volume_col = "volume") {
  res <- mkt_data %>%
    dplyr::arrange(code, date) %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(
      .adv20   = ts_sum(.data[[volume_col]], 20) / 20,
      .vr43    = .data[[volume_col]] / .adv20,
      .dc7     = delta(.data[[close_col]], 7),
      alpha043 = ts_rank(.vr43, 20) * ts_rank(-1 * .dc7, 8)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(-.adv20, -.vr43, -.dc7)

  tibble::as_tibble(res)
}
