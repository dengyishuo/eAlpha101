#' @title Add Alpha 036 Factor
#'
#' @description Computes Alpha 036 as a weighted sum of five cross-sectional
#'   rank components: the 15-day correlation of close-minus-open with lagged
#'   volume, the open-minus-close spread, the 5-day time-series rank of
#'   6-day delayed negative returns, the absolute 6-day correlation between
#'   vwap and 20-day average volume, and the product of the 200-day moving
#'   average deviation from open with the close-open spread.
#'
#' @param mkt_data A data frame or tibble containing panel market data with
#'   columns: date, code, name, open, high, low, close, volume, vwap, returns.
#' @param open_col Character. Name of the open price column. Default is "open".
#' @param close_col Character. Name of the close price column. Default is "close".
#' @param volume_col Character. Name of the volume column. Default is "volume".
#' @param vwap_col Character. Name of the vwap column. Default is "vwap".
#' @param returns_col Character. Name of the returns column. Default is "returns".
#' @param append Logical. If TRUE (default), appends the alpha column to
#'   mkt_data. If FALSE, returns only date, code, name, and alpha036.
#' @param output Character. One of "tibble" (default) or "data.frame".
#'
#' @return A tibble or data frame with an added column alpha036. When
#'   append = FALSE, only date, code, name, and alpha036 are returned.
#'
#' @export
#'
#' @importFrom dplyr arrange group_by mutate ungroup select
#' @importFrom tibble as_tibble
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha036(alpha_sim_data)
add_alpha036 <- function(mkt_data,
                          open_col    = "open",
                          close_col   = "close",
                          volume_col  = "volume",
                          vwap_col    = "vwap",
                          returns_col = "returns",
                          append      = TRUE,
                          output      = c("tibble", "data.frame")) {
  output <- match.arg(output)

  res <- mkt_data %>%
    dplyr::arrange(code, date) %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(
      .co_diff  = .data[[close_col]] - .data[[open_col]],
      .dv1      = delay(.data[[volume_col]], 1),
      .corr36a  = correlation(.co_diff, .dv1, 15),
      .neg_ret6 = delay(-1 * .data[[returns_col]], 6),
      .tsr36    = ts_rank(.neg_ret6, 5),
      .adv20    = ts_sum(.data[[volume_col]], 20) / 20,
      .corr36b  = correlation(.data[[vwap_col]], .adv20, 6),
      .sma200   = ts_sum(.data[[close_col]], 200) / 200,
      .inner36e = (.sma200 - .data[[open_col]]) * .co_diff
    ) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(
      alpha036 = 2.21 * cs_rank(.corr36a) +
                 0.7  * cs_rank(.data[[open_col]] - .data[[close_col]]) +
                 0.73 * cs_rank(.tsr36) +
                 cs_rank(abs(.corr36b)) +
                 0.6  * cs_rank(.inner36e)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(-.co_diff, -.dv1, -.corr36a, -.neg_ret6, -.tsr36,
                  -.adv20, -.corr36b, -.sma200, -.inner36e)

  if (!append) res <- res %>% dplyr::select(date, code, name, alpha036)
  if (output == "data.frame") as.data.frame(res) else tibble::as_tibble(res)
}
