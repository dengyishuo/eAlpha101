#' @title Add Alpha 030 Factor
#'
#' @description Computes Alpha 030 as the product of one minus the
#'   cross-sectional rank of a 3-day sign-of-close-change sum and the ratio
#'   of 5-day to 20-day total volume, combining recent directional price
#'   momentum with short-term volume acceleration.
#'
#' @param mkt_data A data frame or tibble containing panel market data with
#'   columns: date, code, name, open, high, low, close, volume, vwap, returns.
#' @param close_col Character. Name of the close price column. Default is "close".
#' @param volume_col Character. Name of the volume column. Default is "volume".
#' @param append Logical. If TRUE (default), appends the alpha column to
#'   mkt_data. If FALSE, returns only date, code, name, and alpha030.
#' @param output Character. One of "tibble" (default) or "data.frame".
#'
#' @return A tibble or data frame with an added column alpha030. When
#'   append = FALSE, only date, code, name, and alpha030 are returned.
#'
#' @export
#'
#' @importFrom dplyr arrange group_by mutate ungroup select
#' @importFrom tibble as_tibble
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha030(alpha_sim_data)
add_alpha030 <- function(mkt_data,
                          close_col  = "close",
                          volume_col = "volume",
                          append     = TRUE,
                          output     = c("tibble", "data.frame")) {
  output <- match.arg(output)

  res <- mkt_data %>%
    dplyr::arrange(code, date) %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(
      .d1   = delta(.data[[close_col]], 1),
      .s1   = sign(.d1),
      .s2   = sign(delay(.d1, 1)),
      .s3   = sign(delay(.d1, 2)),
      .in30 = .s1 + .s2 + .s3,
      .v5   = ts_sum(.data[[volume_col]], 5),
      .v20  = ts_sum(.data[[volume_col]], 20)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(
      .rk30    = cs_rank(.in30),
      alpha030 = ((1 - .rk30) * .v5) / .v20
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(-.d1, -.s1, -.s2, -.s3, -.in30, -.v5, -.v20, -.rk30)

  if (!append) res <- res %>% dplyr::select(date, code, name, alpha030)
  if (output == "data.frame") as.data.frame(res) else tibble::as_tibble(res)
}
