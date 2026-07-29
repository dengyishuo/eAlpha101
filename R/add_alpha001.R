#' Add Alpha #001 Factor
#'
#' Formula:
#'   (rank(Ts_ArgMax(SignedPower(((returns < 0) ? stddev(returns, 20) : close), 2), 5)) - 0.5)
#'
#' @param mkt_data A data frame containing the required columns.
#' @param close_col Name of the close price column (default "close").
#' @param returns_col Name of the daily returns column (default "returns").
#' @param append If TRUE, append the alpha column to the input data.
#'              If FALSE, return only code, date, and alpha.
#' @param output Output type: "tibble" or "data.frame".
#' @return A data frame or tibble with an additional column `alpha001`.
#' @export
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha001(alpha_sim_data)
add_alpha001 <- function(mkt_data,
                         close_col = "close",
                         returns_col = "returns",
                         append = TRUE,
                         output = c("tibble", "data.frame")) {
  # ── Validate output argument ───────────────────────────────────────────────
  output <- match.arg(output)

  # ── Compute alpha: signed-power condition → argmax → cross-sectional rank ──
  res <- mkt_data %>%
    dplyr::arrange(code, date) %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(
      cond = ifelse(.data[[returns_col]] < 0,
        ts_stddev(.data[[returns_col]], 20), # use rolling std when negative return
        .data[[close_col]]                   # otherwise use close price directly
      ),
      cond2    = signed_power(cond, 2),       # signed square to preserve direction
      argmax_pos = ts_argmax(cond2, 5)       # position of max over 5-day window
    ) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(alpha001 = cs_rank(argmax_pos) - 0.5) %>% # centre rank at zero
    dplyr::ungroup() %>%
    dplyr::select(-cond, -cond2, -argmax_pos) # drop intermediate columns

  # ── Optionally slim output to essential columns ────────────────────────────
  if (!append) res <- res %>% dplyr::select(code, date, alpha001)

  # ── Return in requested format ─────────────────────────────────────────────
  if (output == "data.frame") as.data.frame(res) else tibble::as_tibble(res)
}
