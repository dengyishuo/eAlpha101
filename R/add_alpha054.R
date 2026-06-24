#' Add Alpha 054 Factor
#'
#' @title Add Alpha 054 Factor
#'
#' @description Computes Alpha 054 as a price-range leverage ratio using the
#'   fifth power of open and close prices: the numerator captures the low-to-close
#'   gap scaled by open to the fifth, divided by the high-to-low range scaled by
#'   close to the fifth, with zero-division protection on the denominator.
#'
#' @param mkt_data A long-format panel data frame with columns including date,
#'   code, name, and price/volume columns (open, high, low, close, adjusted,
#'   volume, vwap, returns).
#' @param high_col Character. Name of the high price column. Default is "high".
#' @param close_col Character. Name of the close price column. Default is "close".
#' @param open_col Character. Name of the open price column. Default is "open".
#' @param low_col Character. Name of the low price column. Default is "low".
#'
#' @return A data frame identical to \code{mkt_data} with an additional column
#'   \code{alpha054} containing the computed factor values.
#'
#' @export
#'
#' @importFrom dplyr arrange mutate select if_else
#' @importFrom tibble as_tibble
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha054(alpha_sim_data)
add_alpha054 <- function(mkt_data,
                         high_col  = "high",
                         close_col = "close",
                         open_col  = "open",
                         low_col   = "low") {
  res <- mkt_data %>%
    dplyr::arrange(code, date) %>%
    dplyr::mutate(
      .numer54 = -1 * (.data[[low_col]] - .data[[close_col]]) *
                 (.data[[open_col]]^5),
      .denom54 = dplyr::if_else(
        abs(.data[[low_col]] - .data[[high_col]]) < 1e-8,
        -1e-8,
        .data[[low_col]] - .data[[high_col]]
      ) * .data[[close_col]]^5,
      alpha054 = .numer54 / .denom54
    ) %>%
    dplyr::select(-.numer54, -.denom54)

  tibble::as_tibble(res)
}
