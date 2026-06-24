#' Add Alpha #096 Factor
#'
#' @title Add Alpha #096 Factor
#'
#' @description
#' Alpha 096 takes the negative of the maximum of two time-series ranked decay
#' signals: one from the correlation between ranked vwap and ranked volume, and
#' another from the position of maximum close-to-volume rank correlation,
#' creating a contrarian signal against recent strong vwap-volume alignment.
#'
#' @param mkt_data A data frame containing the required columns.
#' @param close_col Name of the close price column (default "close").
#' @param vwap_col Name of the vwap column (default "vwap").
#' @param volume_col Name of the volume column (default "volume").
#' @param append If TRUE, append the alpha column to the input data.
#'   If FALSE, return only date, code, name, and alpha096.
#' @param output Output type: "tibble" or "data.frame".
#'
#' @return A data frame or tibble with column \code{alpha096}.
#'
#' @export
#'
#' @importFrom dplyr arrange group_by mutate ungroup select
#' @importFrom tibble as_tibble
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha096(alpha_sim_data)
add_alpha096 <- function(mkt_data,
                         close_col  = "close",
                         vwap_col   = "vwap",
                         volume_col = "volume",
                         append     = TRUE,
                         output     = c("tibble", "data.frame")) {
  output <- match.arg(output)

  res <- mkt_data %>%
    dplyr::arrange(code, date) %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(
      .rk_vw96 = cs_rank(.data[[vwap_col]]),
      .rk_v96  = cs_rank(.data[[volume_col]])
    ) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(
      .adv60    = ts_sum(.data[[volume_col]], 60) / 60,
      .corr96a  = correlation(.rk_vw96, .rk_v96, 4),
      .dl96a    = decay_linear(.corr96a, 4),
      .tsr96a   = ts_rank(.dl96a, 8),
      .tsr_c7   = ts_rank(.data[[close_col]], 7),
      .tsr_adv4 = ts_rank(.adv60, 4),
      .corr96b  = correlation(.tsr_c7, .tsr_adv4, 4),
      .arg96    = ts_argmax(.corr96b, 13),
      .dl96b    = decay_linear(.arg96, 14),
      .tsr96b   = ts_rank(.dl96b, 13),
      alpha096  = pmax(.tsr96a, .tsr96b, na.rm = TRUE) * -1
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(
      -.rk_vw96, -.rk_v96, -.adv60, -.corr96a, -.dl96a, -.tsr96a,
      -.tsr_c7, -.tsr_adv4, -.corr96b, -.arg96, -.dl96b, -.tsr96b
    )

  if (!append) {
    res <- res %>% dplyr::select(date, code, name, alpha096)
  }

  if (output == "tibble") {
    res <- tibble::as_tibble(res)
  } else {
    res <- as.data.frame(res)
  }

  res
}
