#' Add Alpha 042 Factor
#'
#' @title Add Alpha 042 Factor
#'
#' @description Computes Alpha 042 as the cross-sectional rank of the
#'   vwap-minus-close spread divided by the rank of the vwap-plus-close sum,
#'   measuring relative price positioning within the day's trading range.
#'
#' @param mkt_data A long-format panel data frame with columns including date,
#'   code, name, and price/volume columns (open, high, low, close, adjusted,
#'   volume, vwap, returns).
#' @param close_col Character. Name of the close price column. Default is "close".
#' @param vwap_col Character. Name of the volume-weighted average price column.
#'   Default is "vwap".
#'
#' @return A data frame identical to \code{mkt_data} with an additional column
#'   \code{alpha042} containing the computed factor values.
#'
#' @export
#'
#' @importFrom dplyr arrange group_by mutate ungroup
#' @importFrom tibble as_tibble
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha042(alpha_sim_data)
add_alpha042 <- function(mkt_data,
                         close_col = "close",
                         vwap_col  = "vwap") {
  res <- mkt_data %>%
    dplyr::arrange(code, date) %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(
      alpha042 = cs_rank(.data[[vwap_col]] - .data[[close_col]]) /
                 cs_rank(.data[[vwap_col]] + .data[[close_col]])
    ) %>%
    dplyr::ungroup()

  tibble::as_tibble(res)
}
