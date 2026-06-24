#' @title Add Alpha 039 Factor
#'
#' @description Computes Alpha 039 as the negative product of the
#'   cross-sectional rank of 7-day close change scaled by one minus the rank
#'   of 9-day linearly decayed volume-to-average-volume ratio, multiplied by
#'   one plus the cross-sectional rank of the 250-day simple moving average of
#'   returns, combining volume-adjusted price momentum with long-term return
#'   trend.
#'
#' @param mkt_data A data frame or tibble containing panel market data with
#'   columns: date, code, name, open, high, low, close, volume, vwap, returns.
#' @param close_col Character. Name of the close price column. Default is "close".
#' @param volume_col Character. Name of the volume column. Default is "volume".
#' @param returns_col Character. Name of the returns column. Default is "returns".
#' @param append Logical. If TRUE (default), appends the alpha column to
#'   mkt_data. If FALSE, returns only date, code, name, and alpha039.
#' @param output Character. One of "tibble" (default) or "data.frame".
#'
#' @return A tibble or data frame with an added column alpha039. When
#'   append = FALSE, only date, code, name, and alpha039 are returned.
#'
#' @export
#'
#' @importFrom dplyr arrange group_by mutate ungroup select
#' @importFrom tibble as_tibble
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha039(alpha_sim_data)
add_alpha039 <- function(mkt_data,
                          close_col   = "close",
                          volume_col  = "volume",
                          returns_col = "returns",
                          append      = TRUE,
                          output      = c("tibble", "data.frame")) {
  output <- match.arg(output)

  res <- mkt_data %>%
    dplyr::arrange(code, date) %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(
      .adv20    = ts_sum(.data[[volume_col]], 20) / 20,
      .vr39     = .data[[volume_col]] / .adv20,
      .dl39     = decay_linear(.vr39, 9),
      .dc7      = delta(.data[[close_col]], 7),
      .sma_r250 = ts_sum(.data[[returns_col]], 250) / 250
    ) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(
      .rk39a   = cs_rank(.dl39),
      .in39    = .dc7 * (1 - .rk39a),
      .rk39b   = cs_rank(.in39),
      .rk39c   = cs_rank(.sma_r250),
      alpha039 = (-1 * .rk39b) * (1 + .rk39c)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(-.adv20, -.vr39, -.dl39, -.dc7, -.sma_r250,
                  -.rk39a, -.in39, -.rk39b, -.rk39c)

  if (!append) res <- res %>% dplyr::select(date, code, name, alpha039)
  if (output == "data.frame") as.data.frame(res) else tibble::as_tibble(res)
}
