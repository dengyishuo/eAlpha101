#' Add Alpha 011 Factor
#'
#' @title Add Alpha 011 Factor
#'
#' @description
#' Computes the WorldQuant Alpha 011 factor using the formula:
#' \code{(rank(ts_max(vwap - close, 3)) + rank(ts_min(vwap - close, 3))) * rank(delta(volume, 3))}.
#' The factor captures the interaction between the spread of vwap versus close price
#' over a 3-day window and the 3-day change in volume, all ranked cross-sectionally.
#'
#' @param mkt_data A data frame containing the required market data columns.
#' @param close_col Name of the close price column (default \code{"close"}).
#' @param vwap_col Name of the volume-weighted average price column (default \code{"vwap"}).
#' @param volume_col Name of the trading volume column (default \code{"volume"}).
#' @param append Logical. If \code{TRUE} (default), appends \code{alpha011} to
#'   \code{mkt_data}. If \code{FALSE}, returns only \code{date}, \code{code},
#'   \code{name}, and \code{alpha011}.
#' @param output Output type: \code{"tibble"} (default) or \code{"data.frame"}.
#'
#' @return A data frame or tibble. If \code{append = TRUE} (default), returns
#'   \code{mkt_data} with an additional column \code{alpha011}. If \code{FALSE},
#'   returns only \code{date}, \code{code}, \code{name}, and \code{alpha011}.
#'
#' @export
#'
#' @importFrom dplyr arrange group_by ungroup mutate select
#' @importFrom tibble as_tibble
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha011(alpha_sim_data)
add_alpha011 <- function(mkt_data,
                          close_col  = "close",
                          vwap_col   = "vwap",
                          volume_col = "volume",
                          append     = TRUE,
                          output     = c("tibble", "data.frame")) {
  output <- match.arg(output)

  res <- mkt_data %>%
    dplyr::arrange(code, date) %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(
      .vc  = .data[[vwap_col]] - .data[[close_col]],
      .mx3 = ts_max(.vc, 3),
      .mn3 = ts_min(.vc, 3),
      .dv3 = delta(.data[[volume_col]], 3)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(
      alpha011 = (cs_rank(.mx3) + cs_rank(.mn3)) * cs_rank(.dv3)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(-.vc, -.mx3, -.mn3, -.dv3)

  if (!append) res <- res %>% dplyr::select(date, code, name, alpha011)
  if (output == "data.frame") as.data.frame(res) else tibble::as_tibble(res)
}
