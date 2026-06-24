#' Add Alpha021 Factor
#'
#' @title Add Alpha021 Factor
#'
#' @description
#' Computes WorldQuant Alpha101 Alpha021. A purely time-series conditional rule:
#' \itemize{
#'   \item \code{-1} if \code{sma(close, 8) + stddev(close, 8) < sma(close, 2)}
#'   \item \code{1} if \code{sma(close, 2) < sma(close, 8) - stddev(close, 8)}
#'   \item \code{1} if \code{volume / adv20 >= 1}
#'   \item \code{-1} otherwise
#' }
#' No cross-sectional rank is applied; the signal is entirely based on
#' time-series moving averages, volatility, and relative volume.
#'
#' @param mkt_data A long-format panel data frame or tibble with columns
#'   \code{date}, \code{code}, \code{name}, and required price/volume columns.
#' @param close_col Name of the close price column (default \code{"close"}).
#' @param volume_col Name of the volume column (default \code{"volume"}).
#' @param append Logical. If \code{TRUE}, append the alpha column to the input
#'   data. If \code{FALSE}, return only \code{date}, \code{code}, \code{name},
#'   and the alpha column.
#' @param output Output type: \code{"tibble"} or \code{"data.frame"}.
#'
#' @return A tibble or data frame with an additional column \code{alpha021}.
#'
#' @export
#'
#' @importFrom dplyr arrange group_by mutate ungroup select case_when
#' @importFrom tibble as_tibble
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha021(alpha_sim_data)
add_alpha021 <- function(mkt_data,
                         close_col  = "close",
                         volume_col = "volume",
                         append     = TRUE,
                         output     = c("tibble", "data.frame")) {
  output <- match.arg(output)

  res <- mkt_data %>%
    dplyr::arrange(code, date) %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(
      .sma8  = ts_sum(.data[[close_col]], 8) / 8,
      .sma2  = ts_sum(.data[[close_col]], 2) / 2,
      .std8  = ts_stddev(.data[[close_col]], 8),
      .adv20 = ts_sum(.data[[volume_col]], 20) / 20,
      alpha021 = dplyr::case_when(
        .sma8 + .std8 < .sma2                                        ~ -1,
        .sma2 < .sma8 - .std8                                        ~ 1,
        !is.na(.adv20) & (.data[[volume_col]] / .adv20 >= 1)         ~ 1,
        TRUE                                                          ~ -1
      )
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(-.sma8, -.sma2, -.std8, -.adv20)

  if (!append) res <- res %>% dplyr::select(date, code, name, alpha021)
  if (output == "data.frame") as.data.frame(res) else tibble::as_tibble(res)
}
