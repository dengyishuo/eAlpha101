#' Add Alpha #094 Factor
#'
#' @title Add Alpha #094 Factor
#'
#' @description
#' Alpha 094 raises the cross-sectional rank of vwap's distance above its
#' recent minimum to the power of the time-series rank of the correlation
#' between vwap and average volume ranks, then inverts the signal, penalizing
#' stocks with strong positive vwap-volume momentum.
#'
#' @param mkt_data A data frame containing the required columns.
#' @param vwap_col Name of the vwap column (default "vwap").
#' @param volume_col Name of the volume column (default "volume").
#' @param append If TRUE, append the alpha column to the input data.
#'   If FALSE, return only date, code, name, and alpha094.
#' @param output Output type: "tibble" or "data.frame".
#'
#' @return A data frame or tibble with column \code{alpha094}.
#'
#' @export
#'
#' @importFrom dplyr arrange group_by mutate ungroup select
#' @importFrom tibble as_tibble
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha094(alpha_sim_data)
add_alpha094 <- function(mkt_data,
                         vwap_col   = "vwap",
                         volume_col = "volume",
                         append     = TRUE,
                         output     = c("tibble", "data.frame")) {
  output <- match.arg(output)

  res <- mkt_data %>%
    dplyr::arrange(code, date) %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(
      .mn_vw12  = ts_min(.data[[vwap_col]], 12),
      .adv60    = ts_sum(.data[[volume_col]], 60) / 60,
      .tsr_vw20 = ts_rank(.data[[vwap_col]], 20),
      .tsr_adv4 = ts_rank(.adv60, 4),
      .corr94   = correlation(.tsr_vw20, .tsr_adv4, 18),
      .tsr94    = ts_rank(.corr94, 3)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(
      .rk94    = cs_rank(.data[[vwap_col]] - .mn_vw12),
      alpha094 = .rk94^.tsr94 * -1
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(-.mn_vw12, -.adv60, -.tsr_vw20, -.tsr_adv4, -.corr94, -.tsr94, -.rk94)

  if (!append) {
    res <- res %>% dplyr::select(date, code, name, alpha094)
  }

  if (output == "tibble") {
    res <- tibble::as_tibble(res)
  } else {
    res <- as.data.frame(res)
  }

  res
}
