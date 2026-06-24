#' Add Alpha #005 Factor
#'
#' Formula:
#'   rank((open - (sum(vwap, 10) / 10))) * (-1 * abs(rank((close - vwap))))
#'
#' @param mkt_data A data frame with columns: code, date, open, vwap, close.
#' @param open_col Name of open price column (default "open").
#' @param vwap_col Name of VWAP column (default "vwap").
#' @param close_col Name of close price column (default "close").
#' @param append If TRUE, append alpha column; if FALSE, return code, date, alpha.
#' @param output Output type: "tibble" or "data.frame".
#' @return A data frame or tibble with an additional column `alpha005`.
#' @export
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha005(alpha_sim_data)
add_alpha005 <- function(mkt_data,
                         open_col = "open",
                         vwap_col = "vwap",
                         close_col = "close",
                         append = TRUE,
                         output = c("tibble", "data.frame")) {
  # ── Validate output argument ───────────────────────────────────────────────
  output <- match.arg(output)

  # ── Time-series rolling sum of vwap (10-day), then cross-sectional factors ─
  res <- mkt_data %>%
    dplyr::arrange(code, date) %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(sum_vwap10 = ts_sum(.data[[vwap_col]], 10)) %>% # 10-day cumulative vwap
    dplyr::ungroup() %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(
      term1     = cs_rank(.data[[open_col]] - (sum_vwap10 / 10)), # open vs average vwap deviation rank
      term2_abs = abs(cs_rank(.data[[close_col]] - .data[[vwap_col]])) # abs rank of close-vwap spread
    ) %>%
    dplyr::ungroup() %>%
    dplyr::mutate(alpha005 = term1 * (-1 * term2_abs)) %>% # product: both terms must align
    dplyr::select(-sum_vwap10, -term1, -term2_abs)

  # ── Optionally slim output ─────────────────────────────────────────────────
  if (!append) res <- res %>% dplyr::select(code, date, alpha005)

  # ── Return in requested format ─────────────────────────────────────────────
  if (output == "data.frame") as.data.frame(res) else tibble::as_tibble(res)
}
