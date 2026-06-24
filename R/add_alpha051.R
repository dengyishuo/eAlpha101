#' Add Alpha 051 Factor
#'
#' @title Add Alpha 051 Factor
#'
#' @description Computes Alpha 051 using a regime rule based on the acceleration
#'   of lagged close prices: returns +1 when the acceleration falls below -0.05
#'   (moderate deceleration), and the negative 1-day price change otherwise.
#'   Uses a less restrictive threshold than Alpha 049.
#'
#' @param mkt_data A long-format panel data frame with columns including date,
#'   code, name, and price/volume columns (open, high, low, close, adjusted,
#'   volume, vwap, returns).
#' @param close_col Character. Name of the close price column. Default is "close".
#'
#' @return A data frame identical to \code{mkt_data} with an additional column
#'   \code{alpha051} containing the computed factor values.
#'
#' @export
#'
#' @importFrom dplyr arrange group_by mutate ungroup select
#' @importFrom tibble as_tibble
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha051(alpha_sim_data)
add_alpha051 <- function(mkt_data,
                         close_col = "close") {
  res <- mkt_data %>%
    dplyr::arrange(code, date) %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(
      .d_c20   = delay(.data[[close_col]], 20),
      .d_c10   = delay(.data[[close_col]], 10),
      .in51    = ((.d_c20 - .d_c10) / 10) - ((.d_c10 - .data[[close_col]]) / 10),
      .dc1     = delta(.data[[close_col]], 1),
      alpha051 = ifelse(!is.na(.in51) & .in51 < -0.05, 1, -1 * .dc1)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(-.d_c20, -.d_c10, -.in51, -.dc1)

  tibble::as_tibble(res)
}
