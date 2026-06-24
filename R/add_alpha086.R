#' Add Alpha #086 Factor
#'
#' @title Add Alpha #086 Factor
#'
#' @description
#' Alpha 086 generates a short signal when the time-series rank of the rolling
#' correlation between close and a smoothed average volume falls below the
#' cross-sectional rank of the close-minus-vwap spread, identifying stocks
#' where institutional flow lags price premium.
#'
#' @param mkt_data A data frame containing the required columns.
#' @param close_col Name of the close price column (default "close").
#' @param vwap_col Name of the vwap column (default "vwap").
#' @param volume_col Name of the volume column (default "volume").
#' @param append If TRUE, append the alpha column to the input data.
#'   If FALSE, return only date, code, name, and alpha086.
#' @param output Output type: "tibble" or "data.frame".
#'
#' @return A data frame or tibble with column \code{alpha086}.
#'
#' @export
#'
#' @importFrom dplyr arrange group_by mutate ungroup select
#' @importFrom tibble as_tibble
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha086(alpha_sim_data)
add_alpha086 <- function(mkt_data,
                         close_col  = "close",
                         vwap_col   = "vwap",
                         volume_col = "volume",
                         append     = TRUE,
                         output     = c("tibble", "data.frame")) {
  output <- match.arg(output)

  res <- mkt_data %>%
    dplyr::arrange(code, date) %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(
      .adv20     = ts_sum(.data[[volume_col]], 20) / 20,
      .sma15_adv = ts_sum(.adv20, 15) / 15,
      .corr86    = correlation(.data[[close_col]], .sma15_adv, 6),
      .tsr86     = ts_rank(.corr86, 20),
      .diff86    = .data[[close_col]] - .data[[vwap_col]]
    ) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(
      alpha086 = as.integer(.tsr86 < cs_rank(.diff86)) * -1L
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(-.adv20, -.sma15_adv, -.corr86, -.tsr86, -.diff86)

  if (!append) {
    res <- res %>% dplyr::select(date, code, name, alpha086)
  }

  if (output == "tibble") {
    res <- tibble::as_tibble(res)
  } else {
    res <- as.data.frame(res)
  }

  res
}
