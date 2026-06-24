#' Add Alpha024 Factor
#'
#' @title Add Alpha024 Factor
#'
#' @description
#' Computes WorldQuant Alpha101 Alpha024:
#' \code{(delta(sma(close, 100), 100) / delay(close, 100) <= 0.05) ?
#' -1 * (close - ts_min(close, 100)) : -1 * delta(close, 3)}.
#' When the 100-day SMA trend is flat or declining (ratio <= 5 percent), it
#' measures distance from the 100-day minimum; otherwise it uses the 3-day
#' momentum reversal.
#'
#' @param mkt_data A long-format panel data frame or tibble with columns
#'   \code{date}, \code{code}, \code{name}, and required price/volume columns.
#' @param close_col Name of the close price column (default \code{"close"}).
#' @param append Logical. If \code{TRUE}, append the alpha column to the input
#'   data. If \code{FALSE}, return only \code{date}, \code{code}, \code{name},
#'   and the alpha column.
#' @param output Output type: \code{"tibble"} or \code{"data.frame"}.
#'
#' @return A tibble or data frame with an additional column \code{alpha024}.
#'
#' @export
#'
#' @importFrom dplyr arrange group_by mutate ungroup select
#' @importFrom tibble as_tibble
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha024(alpha_sim_data)
add_alpha024 <- function(mkt_data,
                         close_col = "close",
                         append    = TRUE,
                         output    = c("tibble", "data.frame")) {
  output <- match.arg(output)

  res <- mkt_data %>%
    dplyr::arrange(code, date) %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(
      .sma100  = ts_sum(.data[[close_col]], 100) / 100,
      .d_sma   = delta(.sma100, 100),
      .delay_c = delay(.data[[close_col]], 100),
      .ratio24 = .d_sma / .delay_c,
      .mn_c100 = ts_min(.data[[close_col]], 100),
      .d_c3    = delta(.data[[close_col]], 3),
      alpha024 = ifelse(!is.na(.ratio24) & .ratio24 <= 0.05,
        -1 * (.data[[close_col]] - .mn_c100),
        -1 * .d_c3
      )
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(-.sma100, -.d_sma, -.delay_c, -.ratio24, -.mn_c100, -.d_c3)

  if (!append) res <- res %>% dplyr::select(date, code, name, alpha024)
  if (output == "data.frame") as.data.frame(res) else tibble::as_tibble(res)
}
