#' Add Alpha 010 Factor
#'
#' @title Add Alpha 010 Factor
#'
#' @description
#' Computes the WorldQuant Alpha 010 factor using the formula:
#' \code{rank(case_when(ts_min(delta(close, 1), 4) > 0 ~ delta(close, 1), ts_max(delta(close, 1), 4) < 0 ~ delta(close, 1), TRUE ~ -delta(close, 1)))}.
#' Similar to Alpha 009 but applies cross-sectional ranking to the conditional
#' 1-day change using a 4-day lookback window.
#'
#' @param mkt_data A data frame containing the required market data columns.
#' @param close_col Name of the close price column (default \code{"close"}).
#' @param append Logical. If \code{TRUE} (default), appends \code{alpha010} to
#'   \code{mkt_data}. If \code{FALSE}, returns only \code{date}, \code{code},
#'   \code{name}, and \code{alpha010}.
#' @param output Output type: \code{"tibble"} (default) or \code{"data.frame"}.
#'
#' @return A data frame or tibble. If \code{append = TRUE} (default), returns
#'   \code{mkt_data} with an additional column \code{alpha010}. If \code{FALSE},
#'   returns only \code{date}, \code{code}, \code{name}, and \code{alpha010}.
#'
#' @export
#'
#' @importFrom dplyr arrange group_by ungroup mutate select case_when
#' @importFrom tibble as_tibble
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha010(alpha_sim_data)
add_alpha010 <- function(mkt_data,
                          close_col = "close",
                          append    = TRUE,
                          output    = c("tibble", "data.frame")) {
  output <- match.arg(output)

  res <- mkt_data %>%
    dplyr::arrange(code, date) %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(
      .d1      = delta(.data[[close_col]], 1),
      .mn4     = ts_min(.d1, 4),
      .mx4     = ts_max(.d1, 4),
      .inner10 = dplyr::case_when(
        .mn4 > 0 ~ .d1,
        .mx4 < 0 ~ .d1,
        TRUE     ~ -.d1
      )
    ) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(alpha010 = cs_rank(.inner10)) %>%
    dplyr::ungroup() %>%
    dplyr::select(-.d1, -.mn4, -.mx4, -.inner10)

  if (!append) res <- res %>% dplyr::select(date, code, name, alpha010)
  if (output == "data.frame") as.data.frame(res) else tibble::as_tibble(res)
}
