#' @title Add Alpha 035 Factor
#'
#' @description Computes Alpha 035 as the product of the 32-day time-series
#'   rank of volume, one minus the 16-day time-series rank of the sum of
#'   close plus high minus low, and one minus the 32-day time-series rank of
#'   returns, identifying stocks with strong recent volume but low price-range
#'   and return ranks as potential long candidates.
#'
#' @param mkt_data A data frame or tibble containing panel market data with
#'   columns: date, code, name, open, high, low, close, volume, vwap, returns.
#' @param close_col Character. Name of the close price column. Default is "close".
#' @param high_col Character. Name of the high price column. Default is "high".
#' @param low_col Character. Name of the low price column. Default is "low".
#' @param volume_col Character. Name of the volume column. Default is "volume".
#' @param returns_col Character. Name of the returns column. Default is "returns".
#' @param append Logical. If TRUE (default), appends the alpha column to
#'   mkt_data. If FALSE, returns only date, code, name, and alpha035.
#' @param output Character. One of "tibble" (default) or "data.frame".
#'
#' @return A tibble or data frame with an added column alpha035. When
#'   append = FALSE, only date, code, name, and alpha035 are returned.
#'
#' @export
#'
#' @importFrom dplyr arrange group_by mutate ungroup select
#' @importFrom tibble as_tibble
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha035(alpha_sim_data)
add_alpha035 <- function(mkt_data,
                          close_col   = "close",
                          high_col    = "high",
                          low_col     = "low",
                          volume_col  = "volume",
                          returns_col = "returns",
                          append      = TRUE,
                          output      = c("tibble", "data.frame")) {
  output <- match.arg(output)

  res <- mkt_data %>%
    dplyr::arrange(code, date) %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(
      .chl     = .data[[close_col]] + .data[[high_col]] - .data[[low_col]],
      alpha035 = ts_rank(.data[[volume_col]], 32) *
                 (1 - ts_rank(.chl, 16)) *
                 (1 - ts_rank(.data[[returns_col]], 32))
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(-.chl)

  if (!append) res <- res %>% dplyr::select(date, code, name, alpha035)
  if (output == "data.frame") as.data.frame(res) else tibble::as_tibble(res)
}
