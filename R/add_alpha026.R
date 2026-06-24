#' @title Add Alpha 026 Factor
#'
#' @description Computes Alpha 026 as the negative of the 3-day rolling maximum
#'   of the 5-day rolling correlation between the 5-day time-series rank of
#'   volume and the 5-day time-series rank of high price, capturing short-term
#'   reversal signals when volume and price rank correlations peak.
#'
#' @param mkt_data A data frame or tibble containing panel market data with
#'   columns: date, code, name, open, high, low, close, volume, vwap, returns.
#' @param volume_col Character. Name of the volume column. Default is "volume".
#' @param high_col Character. Name of the high price column. Default is "high".
#' @param append Logical. If TRUE (default), appends the alpha column to
#'   mkt_data. If FALSE, returns only date, code, name, and alpha026.
#' @param output Character. One of "tibble" (default) or "data.frame".
#'
#' @return A tibble or data frame with an added column alpha026. When
#'   append = FALSE, only date, code, name, and alpha026 are returned.
#'
#' @export
#'
#' @importFrom dplyr arrange group_by mutate ungroup select
#' @importFrom tibble as_tibble
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha026(alpha_sim_data)
add_alpha026 <- function(mkt_data,
                          volume_col = "volume",
                          high_col   = "high",
                          append     = TRUE,
                          output     = c("tibble", "data.frame")) {
  output <- match.arg(output)

  res <- mkt_data %>%
    dplyr::arrange(code, date) %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(
      .tsr_v5  = ts_rank(.data[[volume_col]], 5),
      .tsr_h5  = ts_rank(.data[[high_col]], 5),
      .corr26  = correlation(.tsr_v5, .tsr_h5, 5),
      alpha026 = -1 * ts_max(.corr26, 3)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(-.tsr_v5, -.tsr_h5, -.corr26)

  if (!append) res <- res %>% dplyr::select(date, code, name, alpha026)
  if (output == "data.frame") as.data.frame(res) else tibble::as_tibble(res)
}
