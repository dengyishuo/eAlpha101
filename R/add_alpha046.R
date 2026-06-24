#' Add Alpha 046 Factor
#'
#' @title Add Alpha 046 Factor
#'
#' @description Computes Alpha 046 using a regime-switching rule based on the
#'   acceleration of lagged close prices: assigns -1 for strong upward
#'   acceleration, +1 for downward acceleration, and the negative 1-day price
#'   change otherwise.
#'
#' @param mkt_data A long-format panel data frame with columns including date,
#'   code, name, and price/volume columns (open, high, low, close, adjusted,
#'   volume, vwap, returns).
#' @param close_col Character. Name of the close price column. Default is "close".
#'
#' @return A data frame identical to \code{mkt_data} with an additional column
#'   \code{alpha046} containing the computed factor values.
#'
#' @export
#'
#' @importFrom dplyr arrange group_by mutate ungroup select case_when
#' @importFrom tibble as_tibble
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha046(alpha_sim_data)
add_alpha046 <- function(mkt_data,
                         close_col = "close") {
  res <- mkt_data %>%
    dplyr::arrange(code, date) %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(
      .d_c20   = delay(.data[[close_col]], 20),
      .d_c10   = delay(.data[[close_col]], 10),
      .in46    = ((.d_c20 - .d_c10) / 10) - ((.d_c10 - .data[[close_col]]) / 10),
      .dc1     = delta(.data[[close_col]], 1),
      alpha046 = dplyr::case_when(
        .in46 > 0.25  ~ -1,
        .in46 < 0     ~  1,
        TRUE          ~ -1 * .dc1
      )
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(-.d_c20, -.d_c10, -.in46, -.dc1)

  tibble::as_tibble(res)
}
