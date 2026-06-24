#' Add Alpha #003 Factor
#'
#' Formula:
#'   -1 * correlation(rank(open), rank(volume), 10)
#'
#' @param mkt_data A data frame with columns: code, date, open, volume.
#' @param open_col Name of open price column (default "open").
#' @param volume_col Name of volume column (default "volume").
#' @param append If TRUE, append alpha column; if FALSE, return code, date, alpha.
#' @param output Output type: "tibble" or "data.frame".
#' @return A data frame or tibble with an additional column `alpha003`.
#' @export
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha003(alpha_sim_data)
add_alpha003 <- function(mkt_data,
                         open_col = "open",
                         volume_col = "volume",
                         append = TRUE,
                         output = c("tibble", "data.frame")) {
  # ── Validate output argument ───────────────────────────────────────────────
  output <- match.arg(output)

  # ── Compute cross-sectional ranks, then rolling correlation ───────────────
  res <- mkt_data %>%
    dplyr::arrange(code, date) %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(
      rank_open = cs_rank(.data[[open_col]]),   # cross-sectional rank of open price
      rank_vol  = cs_rank(.data[[volume_col]])  # cross-sectional rank of volume
    ) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(alpha003 = -1 * correlation(rank_open, rank_vol, 10)) %>% # negate: high corr = low alpha
    dplyr::ungroup() %>%
    dplyr::select(-rank_open, -rank_vol)

  # ── Optionally slim output ─────────────────────────────────────────────────
  if (!append) res <- res %>% dplyr::select(code, date, alpha003)

  # ── Return in requested format ─────────────────────────────────────────────
  if (output == "data.frame") as.data.frame(res) else tibble::as_tibble(res)
}
