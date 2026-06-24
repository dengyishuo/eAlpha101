#' Add Alpha020 Factor
#'
#' @title Add Alpha020 Factor
#'
#' @description
#' Computes WorldQuant Alpha101 Alpha020:
#' \code{-1 * rank(open - delay(high, 1)) * rank(open - delay(close, 1)) *
#' rank(open - delay(low, 1))}.
#' Captures how today's open compares to yesterday's high, close, and low,
#' reflecting overnight gap dynamics.
#'
#' @param mkt_data A long-format panel data frame or tibble with columns
#'   \code{date}, \code{code}, \code{name}, and required price/volume columns.
#' @param open_col Name of the open price column (default \code{"open"}).
#' @param high_col Name of the high price column (default \code{"high"}).
#' @param close_col Name of the close price column (default \code{"close"}).
#' @param low_col Name of the low price column (default \code{"low"}).
#' @param append Logical. If \code{TRUE}, append the alpha column to the input
#'   data. If \code{FALSE}, return only \code{date}, \code{code}, \code{name},
#'   and the alpha column.
#' @param output Output type: \code{"tibble"} or \code{"data.frame"}.
#'
#' @return A tibble or data frame with an additional column \code{alpha020}.
#'
#' @export
#'
#' @importFrom dplyr arrange group_by mutate ungroup select
#' @importFrom tibble as_tibble
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha020(alpha_sim_data)
add_alpha020 <- function(mkt_data,
                         open_col  = "open",
                         high_col  = "high",
                         close_col = "close",
                         low_col   = "low",
                         append    = TRUE,
                         output    = c("tibble", "data.frame")) {
  output <- match.arg(output)

  res <- mkt_data %>%
    dplyr::arrange(code, date) %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(
      .oh = .data[[open_col]] - delay(.data[[high_col]], 1),
      .oc = .data[[open_col]] - delay(.data[[close_col]], 1),
      .ol = .data[[open_col]] - delay(.data[[low_col]], 1)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(
      alpha020 = -1 * cs_rank(.oh) * cs_rank(.oc) * cs_rank(.ol)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(-.oh, -.oc, -.ol)

  if (!append) res <- res %>% dplyr::select(date, code, name, alpha020)
  if (output == "data.frame") as.data.frame(res) else tibble::as_tibble(res)
}
