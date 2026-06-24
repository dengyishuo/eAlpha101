#' Add Alpha 041 Factor
#'
#' @title Add Alpha 041 Factor
#'
#' @description Computes Alpha 041 as the geometric mean of high and low prices
#'   minus the volume-weighted average price, capturing deviations of the
#'   theoretical fair price from the traded average.
#'
#' @param mkt_data A long-format panel data frame with columns including date,
#'   code, name, and price/volume columns (open, high, low, close, adjusted,
#'   volume, vwap, returns).
#' @param high_col Character. Name of the high price column. Default is "high".
#' @param low_col Character. Name of the low price column. Default is "low".
#' @param vwap_col Character. Name of the volume-weighted average price column.
#'   Default is "vwap".
#'
#' @return A data frame identical to \code{mkt_data} with an additional column
#'   \code{alpha041} containing the computed factor values.
#'
#' @export
#'
#' @importFrom dplyr arrange mutate
#' @importFrom tibble as_tibble
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha041(alpha_sim_data)
add_alpha041 <- function(mkt_data,
                         high_col  = "high",
                         low_col   = "low",
                         vwap_col  = "vwap") {
  res <- mkt_data %>%
    dplyr::arrange(code, date) %>%
    dplyr::mutate(
      alpha041 = sqrt(.data[[high_col]] * .data[[low_col]]) - .data[[vwap_col]]
    )

  tibble::as_tibble(res)
}
