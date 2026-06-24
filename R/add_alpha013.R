#' Add Alpha 013 Factor
#'
#' @title Add Alpha 013 Factor
#'
#' @description
#' Computes the WorldQuant Alpha 013 factor using the formula:
#' \code{-1 * rank(covariance(rank(close), rank(volume), 5))}.
#' Cross-sectional ranks of close and volume are first computed per date, then a
#' 5-day rolling covariance of those ranked series is computed per stock, and
#' finally the result is cross-sectionally ranked and negated.
#'
#' @param mkt_data A data frame containing the required market data columns.
#' @param close_col Name of the close price column (default \code{"close"}).
#' @param volume_col Name of the trading volume column (default \code{"volume"}).
#' @param append Logical. If \code{TRUE} (default), appends \code{alpha013} to
#'   \code{mkt_data}. If \code{FALSE}, returns only \code{date}, \code{code},
#'   \code{name}, and \code{alpha013}.
#' @param output Output type: \code{"tibble"} (default) or \code{"data.frame"}.
#'
#' @return A data frame or tibble. If \code{append = TRUE} (default), returns
#'   \code{mkt_data} with an additional column \code{alpha013}. If \code{FALSE},
#'   returns only \code{date}, \code{code}, \code{name}, and \code{alpha013}.
#'
#' @export
#'
#' @importFrom dplyr arrange group_by ungroup mutate select
#' @importFrom tibble as_tibble
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha013(alpha_sim_data)
add_alpha013 <- function(mkt_data,
                          close_col  = "close",
                          volume_col = "volume",
                          append     = TRUE,
                          output     = c("tibble", "data.frame")) {
  output <- match.arg(output)

  res <- mkt_data %>%
    dplyr::arrange(code, date) %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(
      .rk_close13 = cs_rank(.data[[close_col]]),
      .rk_vol13   = cs_rank(.data[[volume_col]])
    ) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(.cov13 = covariance(.rk_close13, .rk_vol13, 5)) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(alpha013 = -1 * cs_rank(.cov13)) %>%
    dplyr::ungroup() %>%
    dplyr::select(-.rk_close13, -.rk_vol13, -.cov13)

  if (!append) res <- res %>% dplyr::select(date, code, name, alpha013)
  if (output == "data.frame") as.data.frame(res) else tibble::as_tibble(res)
}
