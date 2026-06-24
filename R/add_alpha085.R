#' Add Alpha #085 Factor
#'
#' @title Add Alpha #085 Factor
#'
#' @description
#' Alpha 085 raises the cross-sectional rank of the rolling correlation between
#' a weighted price blend and average volume to the power of the rank of the
#' correlation between time-series ranked midpoint and volume, combining price
#' and volume momentum signals nonlinearly.
#'
#' @param mkt_data A data frame containing the required columns.
#' @param high_col Name of the high price column (default "high").
#' @param close_col Name of the close price column (default "close").
#' @param low_col Name of the low price column (default "low").
#' @param volume_col Name of the volume column (default "volume").
#' @param append If TRUE, append the alpha column to the input data.
#'   If FALSE, return only date, code, name, and alpha085.
#' @param output Output type: "tibble" or "data.frame".
#'
#' @return A data frame or tibble with column \code{alpha085}.
#'
#' @export
#'
#' @importFrom dplyr arrange group_by mutate ungroup select
#' @importFrom tibble as_tibble
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha085(alpha_sim_data)
add_alpha085 <- function(mkt_data,
                         high_col   = "high",
                         close_col  = "close",
                         low_col    = "low",
                         volume_col = "volume",
                         append     = TRUE,
                         output     = c("tibble", "data.frame")) {
  output <- match.arg(output)

  res <- mkt_data %>%
    dplyr::arrange(code, date) %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(
      .adv30   = ts_sum(.data[[volume_col]], 30) / 30,
      .mix85   = .data[[high_col]] * 0.876703 + .data[[close_col]] * (1 - 0.876703),
      .corr85a = correlation(.mix85, .adv30, 10),
      .tsr_hl4 = ts_rank((.data[[high_col]] + .data[[low_col]]) / 2, 4),
      .tsr_v10 = ts_rank(.data[[volume_col]], 10),
      .corr85b = correlation(.tsr_hl4, .tsr_v10, 7)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(
      alpha085 = cs_rank(.corr85a)^cs_rank(.corr85b)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(-.adv30, -.mix85, -.corr85a, -.tsr_hl4, -.tsr_v10, -.corr85b)

  if (!append) {
    res <- res %>% dplyr::select(date, code, name, alpha085)
  }

  if (output == "tibble") {
    res <- tibble::as_tibble(res)
  } else {
    res <- as.data.frame(res)
  }

  res
}
