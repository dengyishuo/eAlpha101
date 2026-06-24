#' Add Alpha #088 Factor
#'
#' @title Add Alpha #088 Factor
#'
#' @description
#' Alpha 088 takes the minimum of two decay-weighted signals: the cross-sectional
#' rank of a linearly decayed combination of ranked open/low minus ranked high/close,
#' and the time-series rank of a linearly decayed correlation between close rank and
#' average volume rank, combining price structure and volume flow information.
#'
#' @param mkt_data A data frame containing the required columns.
#' @param open_col Name of the open price column (default "open").
#' @param high_col Name of the high price column (default "high").
#' @param close_col Name of the close price column (default "close").
#' @param low_col Name of the low price column (default "low").
#' @param volume_col Name of the volume column (default "volume").
#' @param append If TRUE, append the alpha column to the input data.
#'   If FALSE, return only date, code, name, and alpha088.
#' @param output Output type: "tibble" or "data.frame".
#'
#' @return A data frame or tibble with column \code{alpha088}.
#'
#' @export
#'
#' @importFrom dplyr arrange group_by mutate ungroup select
#' @importFrom tibble as_tibble
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha088(alpha_sim_data)
add_alpha088 <- function(mkt_data,
                         open_col   = "open",
                         high_col   = "high",
                         close_col  = "close",
                         low_col    = "low",
                         volume_col = "volume",
                         append     = TRUE,
                         output     = c("tibble", "data.frame")) {
  output <- match.arg(output)

  res <- mkt_data %>%
    dplyr::arrange(code, date) %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(
      .rk_o88 = cs_rank(.data[[open_col]]),
      .rk_l88 = cs_rank(.data[[low_col]]),
      .rk_h88 = cs_rank(.data[[high_col]]),
      .rk_c88 = cs_rank(.data[[close_col]])
    ) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(
      .in88a     = .rk_o88 + .rk_l88 - .rk_h88 - .rk_c88,
      .dl88a     = decay_linear(.in88a, 8),
      .adv60     = ts_sum(.data[[volume_col]], 60) / 60,
      .tsr_c8    = ts_rank(.data[[close_col]], 8),
      .tsr_adv21 = ts_rank(.adv60, 21),
      .corr88    = correlation(.tsr_c8, .tsr_adv21, 8),
      .dl88b     = decay_linear(.corr88, 7),
      .tsr88b    = ts_rank(.dl88b, 3)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(
      .rk88a   = cs_rank(.dl88a),
      alpha088 = pmin(.rk88a, .tsr88b, na.rm = TRUE)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(
      -.rk_o88, -.rk_l88, -.rk_h88, -.rk_c88, -.in88a, -.dl88a,
      -.adv60, -.tsr_c8, -.tsr_adv21, -.corr88, -.dl88b, -.tsr88b, -.rk88a
    )

  if (!append) {
    res <- res %>% dplyr::select(date, code, name, alpha088)
  }

  if (output == "tibble") {
    res <- tibble::as_tibble(res)
  } else {
    res <- as.data.frame(res)
  }

  res
}
