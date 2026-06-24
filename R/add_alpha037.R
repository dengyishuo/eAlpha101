#' @title Add Alpha 037 Factor
#'
#' @description Computes Alpha 037 as the sum of the cross-sectional rank of
#'   the 200-day rolling correlation between the 1-day lagged open-minus-close
#'   spread and close price, and the cross-sectional rank of the current
#'   open-minus-close spread, combining long-term spread-price relationship
#'   with short-term intraday direction.
#'
#' @param mkt_data A data frame or tibble containing panel market data with
#'   columns: date, code, name, open, high, low, close, volume, vwap, returns.
#' @param open_col Character. Name of the open price column. Default is "open".
#' @param close_col Character. Name of the close price column. Default is "close".
#' @param append Logical. If TRUE (default), appends the alpha column to
#'   mkt_data. If FALSE, returns only date, code, name, and alpha037.
#' @param output Character. One of "tibble" (default) or "data.frame".
#'
#' @return A tibble or data frame with an added column alpha037. When
#'   append = FALSE, only date, code, name, and alpha037 are returned.
#'
#' @export
#'
#' @importFrom dplyr arrange group_by mutate ungroup select
#' @importFrom tibble as_tibble
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha037(alpha_sim_data)
add_alpha037 <- function(mkt_data,
                          open_col  = "open",
                          close_col = "close",
                          append    = TRUE,
                          output    = c("tibble", "data.frame")) {
  output <- match.arg(output)

  res <- mkt_data %>%
    dplyr::arrange(code, date) %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(
      .oc_diff = .data[[open_col]] - .data[[close_col]],
      .d_oc1   = delay(.oc_diff, 1),
      .corr37  = correlation(.d_oc1, .data[[close_col]], 200)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(
      alpha037 = cs_rank(.corr37) + cs_rank(.data[[open_col]] - .data[[close_col]])
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(-.oc_diff, -.d_oc1, -.corr37)

  if (!append) res <- res %>% dplyr::select(date, code, name, alpha037)
  if (output == "data.frame") as.data.frame(res) else tibble::as_tibble(res)
}
