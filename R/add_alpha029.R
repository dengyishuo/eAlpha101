#' @title Add Alpha 029 Factor
#'
#' @description Computes Alpha 029 by combining the 5-day rolling minimum of
#'   a deeply nested cross-sectional and time-series rank transformation of
#'   log-scaled 5-day close momentum with the 5-day time-series rank of the
#'   6-day delayed negative returns, blending medium-term momentum with
#'   short-term reversal signals.
#'
#' @param mkt_data A data frame or tibble containing panel market data with
#'   columns: date, code, name, open, high, low, close, volume, vwap, returns.
#' @param close_col Character. Name of the close price column. Default is "close".
#' @param returns_col Character. Name of the returns column. Default is "returns".
#' @param append Logical. If TRUE (default), appends the alpha column to
#'   mkt_data. If FALSE, returns only date, code, name, and alpha029.
#' @param output Character. One of "tibble" (default) or "data.frame".
#'
#' @return A tibble or data frame with an added column alpha029. When
#'   append = FALSE, only date, code, name, and alpha029 are returned.
#'
#' @export
#'
#' @importFrom dplyr arrange group_by mutate ungroup select
#' @importFrom tibble as_tibble
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha029(alpha_sim_data)
add_alpha029 <- function(mkt_data,
                          close_col   = "close",
                          returns_col = "returns",
                          append      = TRUE,
                          output      = c("tibble", "data.frame")) {
  output <- match.arg(output)

  res <- mkt_data %>%
    dplyr::arrange(code, date) %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(.d5 = delta(.data[[close_col]], 5)) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(
      .rk1_29 = cs_rank(.d5),
      .rk2_29 = cs_rank(-1 * .rk1_29),
      .rk3_29 = cs_rank(.rk2_29)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(.tssum29 = ts_sum(.rk3_29, 2)) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(
      .log29   = log(pmax(.tssum29, 1e-10)),
      .sc29    = scale_alpha(.log29),
      .rk4_29  = cs_rank(.sc29),
      .rk5_29  = cs_rank(.rk4_29)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(
      .part1_29 = ts_min(.rk5_29, 5),
      .negret6  = delay(-1 * .data[[returns_col]], 6),
      .part2_29 = ts_rank(.negret6, 5),
      alpha029  = .part1_29 + .part2_29
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(-.d5, -.rk1_29, -.rk2_29, -.rk3_29, -.tssum29, -.log29,
                  -.sc29, -.rk4_29, -.rk5_29, -.part1_29, -.negret6, -.part2_29)

  if (!append) res <- res %>% dplyr::select(date, code, name, alpha029)
  if (output == "data.frame") as.data.frame(res) else tibble::as_tibble(res)
}
