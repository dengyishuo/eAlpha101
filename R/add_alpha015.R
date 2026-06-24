#' Add Alpha 015 Factor
#'
#' @title Add Alpha 015 Factor
#'
#' @description
#' Computes the WorldQuant Alpha 015 factor using the formula:
#' \code{-1 * ts_sum(rank(correlation(rank(high), rank(volume), 3)), 3)}.
#' Cross-sectional ranks of high price and volume are computed per date, then a
#' 3-day rolling correlation of those ranked series is computed per stock, then
#' that correlation is cross-sectionally ranked per date, and finally a 3-day
#' rolling sum of those ranks is computed per stock and negated.
#'
#' @param mkt_data A data frame containing the required market data columns.
#' @param high_col Name of the high price column (default \code{"high"}).
#' @param volume_col Name of the trading volume column (default \code{"volume"}).
#' @param append Logical. If \code{TRUE} (default), appends \code{alpha015} to
#'   \code{mkt_data}. If \code{FALSE}, returns only \code{date}, \code{code},
#'   \code{name}, and \code{alpha015}.
#' @param output Output type: \code{"tibble"} (default) or \code{"data.frame"}.
#'
#' @return A data frame or tibble. If \code{append = TRUE} (default), returns
#'   \code{mkt_data} with an additional column \code{alpha015}. If \code{FALSE},
#'   returns only \code{date}, \code{code}, \code{name}, and \code{alpha015}.
#'
#' @export
#'
#' @importFrom dplyr arrange group_by ungroup mutate select
#' @importFrom tibble as_tibble
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha015(alpha_sim_data)
add_alpha015 <- function(mkt_data,
                          high_col   = "high",
                          volume_col = "volume",
                          append     = TRUE,
                          output     = c("tibble", "data.frame")) {
  output <- match.arg(output)

  res <- mkt_data %>%
    dplyr::arrange(code, date) %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(
      .rk_high15 = cs_rank(.data[[high_col]]),
      .rk_vol15  = cs_rank(.data[[volume_col]])
    ) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(.corr15 = correlation(.rk_high15, .rk_vol15, 3)) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(.rk_corr15 = cs_rank(.corr15)) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(alpha015 = -1 * ts_sum(.rk_corr15, 3)) %>%
    dplyr::ungroup() %>%
    dplyr::select(-.rk_high15, -.rk_vol15, -.corr15, -.rk_corr15)

  if (!append) res <- res %>% dplyr::select(date, code, name, alpha015)
  if (output == "data.frame") as.data.frame(res) else tibble::as_tibble(res)
}
