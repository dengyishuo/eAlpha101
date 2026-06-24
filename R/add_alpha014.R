#' Add Alpha 014 Factor
#'
#' @title Add Alpha 014 Factor
#'
#' @description
#' Computes the WorldQuant Alpha 014 factor using the formula:
#' \code{(-1 * rank(delta(returns, 3))) * correlation(open, volume, 10)}.
#' The factor combines a cross-sectional rank of the 3-day change in returns
#' (negated) with the 10-day rolling correlation between open price and volume,
#' computed per stock.
#'
#' @param mkt_data A data frame containing the required market data columns.
#' @param open_col Name of the open price column (default \code{"open"}).
#' @param returns_col Name of the daily returns column (default \code{"returns"}).
#' @param volume_col Name of the trading volume column (default \code{"volume"}).
#' @param append Logical. If \code{TRUE} (default), appends \code{alpha014} to
#'   \code{mkt_data}. If \code{FALSE}, returns only \code{date}, \code{code},
#'   \code{name}, and \code{alpha014}.
#' @param output Output type: \code{"tibble"} (default) or \code{"data.frame"}.
#'
#' @return A data frame or tibble. If \code{append = TRUE} (default), returns
#'   \code{mkt_data} with an additional column \code{alpha014}. If \code{FALSE},
#'   returns only \code{date}, \code{code}, \code{name}, and \code{alpha014}.
#'
#' @export
#'
#' @importFrom dplyr arrange group_by ungroup mutate select
#' @importFrom tibble as_tibble
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha014(alpha_sim_data)
add_alpha014 <- function(mkt_data,
                          open_col    = "open",
                          returns_col = "returns",
                          volume_col  = "volume",
                          append      = TRUE,
                          output      = c("tibble", "data.frame")) {
  output <- match.arg(output)

  res <- mkt_data %>%
    dplyr::arrange(code, date) %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(
      .d_ret3  = delta(.data[[returns_col]], 3),
      .corr_ov = correlation(.data[[open_col]], .data[[volume_col]], 10)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(
      alpha014 = (-1 * cs_rank(.d_ret3)) * .corr_ov
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(-.d_ret3, -.corr_ov)

  if (!append) res <- res %>% dplyr::select(date, code, name, alpha014)
  if (output == "data.frame") as.data.frame(res) else tibble::as_tibble(res)
}
