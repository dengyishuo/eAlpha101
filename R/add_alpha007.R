#' Add Alpha #007 Factor
#'
#' Formula:
#'   ((adv20 < volume) ? ((-1 * ts_rank(abs(delta(close, 7)), 60)) * sign(delta(close, 7))) : (-1 * 1))
#'
#' @param mkt_data A data frame with columns: code, date, adv20, volume, close.
#' @param adv20_col Name of adv20 column (default "adv20").
#' @param volume_col Name of volume column (default "volume").
#' @param close_col Name of close price column (default "close").
#' @param append If TRUE, append alpha column; if FALSE, return code, date, alpha.
#' @param output Output type: "tibble" or "data.frame".
#' @return A data frame or tibble with an additional column `alpha007`.
#' @export
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha007(alpha_sim_data)
add_alpha007 <- function(mkt_data,
                         adv20_col = "adv20",
                         volume_col = "volume",
                         close_col = "close",
                         append = TRUE,
                         output = c("tibble", "data.frame")) {
  # ── Validate output argument ───────────────────────────────────────────────
  output <- match.arg(output)

  # ── Compute delta, time-series rank of abs delta, and conditional alpha ────
  res <- mkt_data %>%
    dplyr::arrange(code, date) %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(
      delta7      = delta(.data[[close_col]], 7),      # 7-day price change
      abs_delta7  = abs(delta7),                       # magnitude for ranking
      sign_delta7 = sign(delta7),                      # direction preserved by sign
      tsr_abs     = ts_rank(abs_delta7, 60),           # rank magnitude over 60-day window
      alpha007    = dplyr::if_else(
        .data[[adv20_col]] < .data[[volume_col]],      # high volume day relative to 20-day avg
        (-1 * tsr_abs) * sign_delta7,                  # active regime: counter-trend on large moves
        -1                                             # inactive regime: flat negative signal
      )
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(-delta7, -abs_delta7, -sign_delta7, -tsr_abs)

  # ── Optionally slim output ─────────────────────────────────────────────────
  if (!append) res <- res %>% dplyr::select(code, date, alpha007)

  # ── Return in requested format ─────────────────────────────────────────────
  if (output == "data.frame") as.data.frame(res) else tibble::as_tibble(res)
}
