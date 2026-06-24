#' Add Alpha #095 Factor
#'
#' @title Add Alpha #095 Factor
#'
#' @description
#' Alpha 095 generates a binary signal when the cross-sectional rank of the
#' open price's distance above its recent minimum is less than the time-series
#' rank of the fifth power of the correlation between smoothed midpoint and
#' smoothed average volume, identifying stocks with low open momentum but strong
#' price-volume alignment.
#'
#' @param mkt_data A data frame containing the required columns.
#' @param open_col Name of the open price column (default "open").
#' @param high_col Name of the high price column (default "high").
#' @param low_col Name of the low price column (default "low").
#' @param volume_col Name of the volume column (default "volume").
#' @param append If TRUE, append the alpha column to the input data.
#'   If FALSE, return only date, code, name, and alpha095.
#' @param output Output type: "tibble" or "data.frame".
#'
#' @return A data frame or tibble with column \code{alpha095}.
#'
#' @export
#'
#' @importFrom dplyr arrange group_by mutate ungroup select
#' @importFrom tibble as_tibble
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha095(alpha_sim_data)
add_alpha095 <- function(mkt_data,
                         open_col   = "open",
                         high_col   = "high",
                         low_col    = "low",
                         volume_col = "volume",
                         append     = TRUE,
                         output     = c("tibble", "data.frame")) {
  output <- match.arg(output)

  res <- mkt_data %>%
    dplyr::arrange(code, date) %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(
      .mn_o12    = ts_min(.data[[open_col]], 12),
      .adv40     = ts_sum(.data[[volume_col]], 40) / 40,
      .sma19_hl  = ts_sum((.data[[high_col]] + .data[[low_col]]) / 2, 19) / 19,
      .sma19_adv = ts_sum(.adv40, 19) / 19,
      .corr95    = correlation(.sma19_hl, .sma19_adv, 13)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(
      .rk95a = cs_rank(.data[[open_col]] - .mn_o12),
      .rk95b = cs_rank(.corr95)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(
      .pow95   = .rk95b^5,
      .tsr95   = ts_rank(.pow95, 12),
      alpha095 = as.integer(.rk95a < .tsr95)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(-.mn_o12, -.adv40, -.sma19_hl, -.sma19_adv, -.corr95, -.rk95a, -.rk95b, -.pow95, -.tsr95)

  if (!append) {
    res <- res %>% dplyr::select(date, code, name, alpha095)
  }

  if (output == "tibble") {
    res <- tibble::as_tibble(res)
  } else {
    res <- as.data.frame(res)
  }

  res
}
