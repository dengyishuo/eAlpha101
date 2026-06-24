#' Add Alpha #099 Factor
#'
#' @title Add Alpha #099 Factor
#'
#' @description
#' Alpha 099 generates a short signal when the rank of the correlation between
#' smoothed midpoint and smoothed average volume is less than the rank of the
#' direct correlation between low and volume, identifying stocks where the
#' broader price-volume trend lags the short-term low-volume relationship.
#'
#' @param mkt_data A data frame containing the required columns.
#' @param high_col Name of the high price column (default "high").
#' @param low_col Name of the low price column (default "low").
#' @param volume_col Name of the volume column (default "volume").
#' @param append If TRUE, append the alpha column to the input data.
#'   If FALSE, return only date, code, name, and alpha099.
#' @param output Output type: "tibble" or "data.frame".
#'
#' @return A data frame or tibble with column \code{alpha099}.
#'
#' @export
#'
#' @importFrom dplyr arrange group_by mutate ungroup select
#' @importFrom tibble as_tibble
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha099(alpha_sim_data)
add_alpha099 <- function(mkt_data,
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
      .adv60     = ts_sum(.data[[volume_col]], 60) / 60,
      .sma20_hl  = ts_sum((.data[[high_col]] + .data[[low_col]]) / 2, 20) / 20,
      .sma20_adv = ts_sum(.adv60, 20) / 20,
      .corr99a   = correlation(.sma20_hl, .sma20_adv, 9),
      .corr99b   = correlation(.data[[low_col]], .data[[volume_col]], 6)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(
      alpha099 = as.integer(cs_rank(.corr99a) < cs_rank(.corr99b)) * -1L
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(-.adv60, -.sma20_hl, -.sma20_adv, -.corr99a, -.corr99b)

  if (!append) {
    res <- res %>% dplyr::select(date, code, name, alpha099)
  }

  if (output == "tibble") {
    res <- tibble::as_tibble(res)
  } else {
    res <- as.data.frame(res)
  }

  res
}
