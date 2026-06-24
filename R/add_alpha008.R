#' Add Alpha 008 Factor
#'
#' @title Add Alpha 008 Factor
#'
#' @description
#' Computes the WorldQuant Alpha 008 factor using the formula:
#' \code{-1 * rank(((sum(open, 5) * sum(returns, 5)) - delay((sum(open, 5) * sum(returns, 5)), 10)))}.
#' The factor captures reversals by ranking the change in the 5-day open-times-returns
#' product over a 10-day lag.
#'
#' @param mkt_data A data frame containing the required market data columns.
#' @param open_col Name of the open price column (default \code{"open"}).
#' @param returns_col Name of the daily returns column (default \code{"returns"}).
#' @param append Logical. If \code{TRUE} (default), appends \code{alpha008} to
#'   \code{mkt_data}. If \code{FALSE}, returns only \code{date}, \code{code},
#'   \code{name}, and \code{alpha008}.
#' @param output Output type: \code{"tibble"} (default) or \code{"data.frame"}.
#'
#' @return A data frame or tibble. If \code{append = TRUE} (default), returns
#'   \code{mkt_data} with an additional column \code{alpha008}. If \code{FALSE},
#'   returns only \code{date}, \code{code}, \code{name}, and \code{alpha008}.
#'
#' @export
#'
#' @importFrom dplyr arrange group_by ungroup mutate select
#' @importFrom tibble as_tibble
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha008(alpha_sim_data)
add_alpha008 <- function(mkt_data,
                         open_col = "open",
                         returns_col = "returns",
                         append = TRUE,
                         output = c("tibble", "data.frame")) {
  output <- match.arg(output)

  res <- mkt_data %>%
    dplyr::arrange(code, date) %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(
      .s_open5 = ts_sum(.data[[open_col]], 5),
      .s_ret5  = ts_sum(.data[[returns_col]], 5),
      .prod8   = .s_open5 * .s_ret5,
      .diff8   = .prod8 - delay(.prod8, 10)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(alpha008 = -1 * cs_rank(.diff8)) %>%
    dplyr::ungroup() %>%
    dplyr::select(-.s_open5, -.s_ret5, -.prod8, -.diff8)

  if (!append) res <- res %>% dplyr::select(date, code, name, alpha008)
  if (output == "data.frame") as.data.frame(res) else tibble::as_tibble(res)
}
