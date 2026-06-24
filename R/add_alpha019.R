#' Add Alpha019 Factor
#'
#' @title Add Alpha019 Factor
#'
#' @description
#' Computes WorldQuant Alpha101 Alpha019:
#' \code{(-1 * sign((close - delay(close, 7)) + delta(close, 7))) *
#' (1 + rank(1 + ts_sum(returns, 250)))}.
#' The inner sign expression equals \code{sign(2 * delta(close, 7))}, which
#' simplifies to \code{sign(delta(close, 7))}. Multiplied by a long-window
#' cumulative returns rank adjustment.
#'
#' @param mkt_data A long-format panel data frame or tibble with columns
#'   \code{date}, \code{code}, \code{name}, and required price/volume columns.
#' @param close_col Name of the close price column (default \code{"close"}).
#' @param returns_col Name of the daily returns column (default \code{"returns"}).
#' @param append Logical. If \code{TRUE}, append the alpha column to the input
#'   data. If \code{FALSE}, return only \code{date}, \code{code}, \code{name},
#'   and the alpha column.
#' @param output Output type: \code{"tibble"} or \code{"data.frame"}.
#'
#' @return A tibble or data frame with an additional column \code{alpha019}.
#'
#' @export
#'
#' @importFrom dplyr arrange group_by mutate ungroup select
#' @importFrom tibble as_tibble
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha019(alpha_sim_data)
add_alpha019 <- function(mkt_data,
                         close_col   = "close",
                         returns_col = "returns",
                         append      = TRUE,
                         output      = c("tibble", "data.frame")) {
  output <- match.arg(output)

  res <- mkt_data %>%
    dplyr::arrange(code, date) %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(
      .d7    = delta(.data[[close_col]], 7),
      .in19  = (.data[[close_col]] - delay(.data[[close_col]], 7)) + .d7,
      .sr250 = ts_sum(.data[[returns_col]], 250)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(
      alpha019 = (-1 * sign(.in19)) * (1 + cs_rank(1 + .sr250))
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(-.d7, -.in19, -.sr250)

  if (!append) res <- res %>% dplyr::select(date, code, name, alpha019)
  if (output == "data.frame") as.data.frame(res) else tibble::as_tibble(res)
}
