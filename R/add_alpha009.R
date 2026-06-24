#' Add Alpha 009 Factor
#'
#' @title Add Alpha 009 Factor
#'
#' @description
#' Computes the WorldQuant Alpha 009 factor using the formula:
#' \code{(ts_min(delta(close, 1), 5) > 0) ? delta(close, 1) : (ts_max(delta(close, 1), 5) < 0 ? delta(close, 1) : -delta(close, 1))}.
#' The factor uses trend filtering: when all recent 1-day changes are positive the
#' raw change is used; when all are negative the raw change is also used; otherwise
#' the sign is reversed to fade the move.
#'
#' @param mkt_data A data frame containing the required market data columns.
#' @param close_col Name of the close price column (default \code{"close"}).
#' @param append Logical. If \code{TRUE} (default), appends \code{alpha009} to
#'   \code{mkt_data}. If \code{FALSE}, returns only \code{date}, \code{code},
#'   \code{name}, and \code{alpha009}.
#' @param output Output type: \code{"tibble"} (default) or \code{"data.frame"}.
#'
#' @return A data frame or tibble. If \code{append = TRUE} (default), returns
#'   \code{mkt_data} with an additional column \code{alpha009}. If \code{FALSE},
#'   returns only \code{date}, \code{code}, \code{name}, and \code{alpha009}.
#'
#' @export
#'
#' @importFrom dplyr arrange group_by ungroup mutate select case_when
#' @importFrom tibble as_tibble
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha009(alpha_sim_data)
add_alpha009 <- function(mkt_data,
                          close_col = "close",
                          append    = TRUE,
                          output    = c("tibble", "data.frame")) {
  output <- match.arg(output)

  res <- mkt_data %>%
    dplyr::arrange(code, date) %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(
      .d1  = delta(.data[[close_col]], 1),
      .mn5 = ts_min(.d1, 5),
      .mx5 = ts_max(.d1, 5),
      alpha009 = dplyr::case_when(
        .mn5 > 0 ~ .d1,
        .mx5 < 0 ~ .d1,
        TRUE     ~ -.d1
      )
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(-.d1, -.mn5, -.mx5)

  if (!append) res <- res %>% dplyr::select(date, code, name, alpha009)
  if (output == "data.frame") as.data.frame(res) else tibble::as_tibble(res)
}
