#' Add Alpha #006 Factor
#'
#' Formula:
#'   -1 * correlation(open, volume, 10)
#'
#' @param mkt_data A data frame with columns: code, date, open, volume.
#' @param open_col Name of open price column (default "open").
#' @param volume_col Name of volume column (default "volume").
#' @param append If TRUE, append alpha column; if FALSE, return code, date, alpha.
#' @param output Output type: "tibble" or "data.frame".
#' @return A data frame or tibble with an additional column `alpha006`.
#' @export
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha006(alpha_sim_data)
add_alpha006 <- function(mkt_data,
                         open_col = "open",
                         volume_col = "volume",
                         append = TRUE,
                         output = c("tibble", "data.frame")) {
  # ── Validate output argument ───────────────────────────────────────────────
  output <- match.arg(output)

  # ── Rolling 10-day correlation between open and volume, negated ───────────
  res <- mkt_data %>%
    dplyr::arrange(code, date) %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(
      alpha006 = -1 * correlation(.data[[open_col]], .data[[volume_col]], 10) # negate: positive open-volume corr is bearish
    ) %>%
    dplyr::ungroup()

  # ── Optionally slim output ─────────────────────────────────────────────────
  if (!append) res <- res %>% dplyr::select(code, date, alpha006)

  # ── Return in requested format ─────────────────────────────────────────────
  if (output == "data.frame") as.data.frame(res) else tibble::as_tibble(res)
}
