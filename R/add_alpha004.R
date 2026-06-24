#' Add Alpha #004 Factor
#'
#' Formula:
#'   -1 * Ts_Rank(rank(low), 9)
#'
#' @param mkt_data A data frame with columns: code, date, low.
#' @param low_col Name of low price column (default "low").
#' @param append If TRUE, append alpha column; if FALSE, return code, date, alpha.
#' @param output Output type: "tibble" or "data.frame".
#' @return A data frame or tibble with an additional column `alpha004`.
#' @export
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha004(alpha_sim_data)
add_alpha004 <- function(mkt_data,
                         low_col = "low",
                         append = TRUE,
                         output = c("tibble", "data.frame")) {
  # ── Validate output argument ───────────────────────────────────────────────
  output <- match.arg(output)

  # ── Cross-sectional rank of low, then time-series rank over 9 days ────────
  res <- mkt_data %>%
    dplyr::arrange(code, date) %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(rank_low = cs_rank(.data[[low_col]])) %>% # rank low across stocks each day
    dplyr::ungroup() %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(alpha004 = -1 * ts_rank(rank_low, 9)) %>% # negate: persistently low rank = positive signal
    dplyr::ungroup() %>%
    dplyr::select(-rank_low)

  # ── Optionally slim output ─────────────────────────────────────────────────
  if (!append) res <- res %>% dplyr::select(code, date, alpha004)

  # ── Return in requested format ─────────────────────────────────────────────
  if (output == "data.frame") as.data.frame(res) else tibble::as_tibble(res)
}
