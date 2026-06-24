#' @title Add Alpha 040 Factor
#'
#' @description Computes Alpha 040 as the negative product of the
#'   cross-sectional rank of the 10-day rolling standard deviation of high
#'   price and the 10-day rolling correlation between high price and volume,
#'   penalizing stocks with both high price volatility and strong positive
#'   price-volume correlation.
#'
#' @param mkt_data A data frame or tibble containing panel market data with
#'   columns: date, code, name, open, high, low, close, volume, vwap, returns.
#' @param high_col Character. Name of the high price column. Default is "high".
#' @param volume_col Character. Name of the volume column. Default is "volume".
#' @param append Logical. If TRUE (default), appends the alpha column to
#'   mkt_data. If FALSE, returns only date, code, name, and alpha040.
#' @param output Character. One of "tibble" (default) or "data.frame".
#'
#' @return A tibble or data frame with an added column alpha040. When
#'   append = FALSE, only date, code, name, and alpha040 are returned.
#'
#' @export
#'
#' @importFrom dplyr arrange group_by mutate ungroup select
#' @importFrom tibble as_tibble
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha040(alpha_sim_data)
add_alpha040 <- function(mkt_data,
                          high_col   = "high",
                          volume_col = "volume",
                          append     = TRUE,
                          output     = c("tibble", "data.frame")) {
  output <- match.arg(output)

  res <- mkt_data %>%
    dplyr::arrange(code, date) %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(
      .std_h10 = ts_stddev(.data[[high_col]], 10),
      .corr_hv = correlation(.data[[high_col]], .data[[volume_col]], 10)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(
      alpha040 = -1 * cs_rank(.std_h10) * .corr_hv
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(-.std_h10, -.corr_hv)

  if (!append) res <- res %>% dplyr::select(date, code, name, alpha040)
  if (output == "data.frame") as.data.frame(res) else tibble::as_tibble(res)
}
