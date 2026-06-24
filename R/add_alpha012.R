#' Add Alpha 012 Factor
#'
#' @title Add Alpha 012 Factor
#'
#' @description
#' Computes the WorldQuant Alpha 012 factor using the formula:
#' \code{sign(delta(volume, 1)) * (-1 * delta(close, 1))}.
#' The factor bets on a reversal of the close price change when confirmed by the
#' direction of the 1-day volume change. It is purely a time-series signal with
#' no cross-sectional ranking.
#'
#' @param mkt_data A data frame containing the required market data columns.
#' @param close_col Name of the close price column (default \code{"close"}).
#' @param volume_col Name of the trading volume column (default \code{"volume"}).
#' @param append Logical. If \code{TRUE} (default), appends \code{alpha012} to
#'   \code{mkt_data}. If \code{FALSE}, returns only \code{date}, \code{code},
#'   \code{name}, and \code{alpha012}.
#' @param output Output type: \code{"tibble"} (default) or \code{"data.frame"}.
#'
#' @return A data frame or tibble. If \code{append = TRUE} (default), returns
#'   \code{mkt_data} with an additional column \code{alpha012}. If \code{FALSE},
#'   returns only \code{date}, \code{code}, \code{name}, and \code{alpha012}.
#'
#' @export
#'
#' @importFrom dplyr arrange group_by ungroup mutate select
#' @importFrom tibble as_tibble
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha012(alpha_sim_data)
add_alpha012 <- function(mkt_data,
                          close_col  = "close",
                          volume_col = "volume",
                          append     = TRUE,
                          output     = c("tibble", "data.frame")) {
  output <- match.arg(output)

  res <- mkt_data %>%
    dplyr::arrange(code, date) %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(
      alpha012 = sign(delta(.data[[volume_col]], 1)) * (-1 * delta(.data[[close_col]], 1))
    ) %>%
    dplyr::ungroup()

  if (!append) res <- res %>% dplyr::select(date, code, name, alpha012)
  if (output == "data.frame") as.data.frame(res) else tibble::as_tibble(res)
}
