#' @title Add Alpha 027 Factor
#'
#' @description Computes Alpha 027 as a binary signal equal to -1 when the
#'   cross-sectional rank of the 2-day simple moving average of the 6-day
#'   rolling correlation between ranked volume and ranked vwap exceeds 0.5,
#'   and 1 otherwise, identifying stocks where volume-price rank correlation
#'   is unusually high.
#'
#' @param mkt_data A data frame or tibble containing panel market data with
#'   columns: date, code, name, open, high, low, close, volume, vwap, returns.
#' @param volume_col Character. Name of the volume column. Default is "volume".
#' @param vwap_col Character. Name of the vwap column. Default is "vwap".
#' @param append Logical. If TRUE (default), appends the alpha column to
#'   mkt_data. If FALSE, returns only date, code, name, and alpha027.
#' @param output Character. One of "tibble" (default) or "data.frame".
#'
#' @return A tibble or data frame with an added column alpha027. When
#'   append = FALSE, only date, code, name, and alpha027 are returned.
#'
#' @export
#'
#' @importFrom dplyr arrange group_by mutate ungroup select
#' @importFrom tibble as_tibble
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha027(alpha_sim_data)
add_alpha027 <- function(mkt_data,
                          volume_col = "volume",
                          vwap_col   = "vwap",
                          append     = TRUE,
                          output     = c("tibble", "data.frame")) {
  output <- match.arg(output)

  res <- mkt_data %>%
    dplyr::arrange(code, date) %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(
      .rk_v27  = cs_rank(.data[[volume_col]]),
      .rk_vw27 = cs_rank(.data[[vwap_col]])
    ) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(
      .corr27  = correlation(.rk_v27, .rk_vw27, 6),
      .sma2_27 = ts_sum(.corr27, 2) / 2
    ) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(
      .rk27    = cs_rank(.sma2_27),
      alpha027 = ifelse(.rk27 > 0.5, -1, 1)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(-.rk_v27, -.rk_vw27, -.corr27, -.sma2_27, -.rk27)

  if (!append) res <- res %>% dplyr::select(date, code, name, alpha027)
  if (output == "data.frame") as.data.frame(res) else tibble::as_tibble(res)
}
