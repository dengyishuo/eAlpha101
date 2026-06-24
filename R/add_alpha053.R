#' Add Alpha 053 Factor
#'
#' @title Add Alpha 053 Factor
#'
#' @description Computes Alpha 053 as the negative 9-day change of a
#'   normalised intraday momentum ratio, where the ratio measures how much of
#'   the close-to-low range is recaptured relative to the full high-low range,
#'   with zero-division protection applied.
#'
#' @param mkt_data A long-format panel data frame with columns including date,
#'   code, name, and price/volume columns (open, high, low, close, adjusted,
#'   volume, vwap, returns).
#' @param high_col Character. Name of the high price column. Default is "high".
#' @param close_col Character. Name of the close price column. Default is "close".
#' @param low_col Character. Name of the low price column. Default is "low".
#'
#' @return A data frame identical to \code{mkt_data} with an additional column
#'   \code{alpha053} containing the computed factor values.
#'
#' @export
#'
#' @importFrom dplyr arrange group_by mutate ungroup select if_else
#' @importFrom tibble as_tibble
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha053(alpha_sim_data)
add_alpha053 <- function(mkt_data,
                         high_col  = "high",
                         close_col = "close",
                         low_col   = "low") {
  res <- mkt_data %>%
    dplyr::arrange(code, date) %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(
      .denom53 = dplyr::if_else(
        abs(.data[[close_col]] - .data[[low_col]]) < 1e-8,
        1e-8,
        .data[[close_col]] - .data[[low_col]]
      ),
      .inner53 = (.data[[close_col]] - .data[[low_col]] -
                  (.data[[high_col]] - .data[[close_col]])) / .denom53,
      alpha053 = -1 * delta(.inner53, 9)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(-.denom53, -.inner53)

  tibble::as_tibble(res)
}
