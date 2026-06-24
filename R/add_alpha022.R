#' Add Alpha022 Factor
#'
#' @title Add Alpha022 Factor
#'
#' @description
#' Computes WorldQuant Alpha101 Alpha022:
#' \code{-1 * delta(correlation(high, volume, 5), 5) * rank(stddev(close, 20))}.
#' Measures the change in the high-volume correlation over 5 days, scaled by
#' cross-sectional rank of 20-day close volatility.
#'
#' @param mkt_data A long-format panel data frame or tibble with columns
#'   \code{date}, \code{code}, \code{name}, and required price/volume columns.
#' @param high_col Name of the high price column (default \code{"high"}).
#' @param close_col Name of the close price column (default \code{"close"}).
#' @param volume_col Name of the volume column (default \code{"volume"}).
#' @param append Logical. If \code{TRUE}, append the alpha column to the input
#'   data. If \code{FALSE}, return only \code{date}, \code{code}, \code{name},
#'   and the alpha column.
#' @param output Output type: \code{"tibble"} or \code{"data.frame"}.
#'
#' @return A tibble or data frame with an additional column \code{alpha022}.
#'
#' @export
#'
#' @importFrom dplyr arrange group_by mutate ungroup select
#' @importFrom tibble as_tibble
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha022(alpha_sim_data)
add_alpha022 <- function(mkt_data,
                         high_col   = "high",
                         close_col  = "close",
                         volume_col = "volume",
                         append     = TRUE,
                         output     = c("tibble", "data.frame")) {
  output <- match.arg(output)

  res <- mkt_data %>%
    dplyr::arrange(code, date) %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(
      .corr_hv5 = correlation(.data[[high_col]], .data[[volume_col]], 5),
      .d_corr5  = delta(.corr_hv5, 5),
      .std_c20  = ts_stddev(.data[[close_col]], 20)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(alpha022 = -1 * .d_corr5 * cs_rank(.std_c20)) %>%
    dplyr::ungroup() %>%
    dplyr::select(-.corr_hv5, -.d_corr5, -.std_c20)

  if (!append) res <- res %>% dplyr::select(date, code, name, alpha022)
  if (output == "data.frame") as.data.frame(res) else tibble::as_tibble(res)
}
