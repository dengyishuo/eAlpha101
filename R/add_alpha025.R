#' Add Alpha025 Factor
#'
#' @title Add Alpha025 Factor
#'
#' @description
#' Computes WorldQuant Alpha101 Alpha025:
#' \code{rank((-1 * returns) * adv20 * vwap * (high - close))}.
#' Cross-sectionally ranks the product of negated returns, 20-day average
#' volume, VWAP, and the high-minus-close spread.
#'
#' @param mkt_data A long-format panel data frame or tibble with columns
#'   \code{date}, \code{code}, \code{name}, and required price/volume columns.
#' @param high_col Name of the high price column (default \code{"high"}).
#' @param close_col Name of the close price column (default \code{"close"}).
#' @param volume_col Name of the volume column (default \code{"volume"}).
#' @param vwap_col Name of the volume-weighted average price column (default \code{"vwap"}).
#' @param returns_col Name of the daily returns column (default \code{"returns"}).
#' @param append Logical. If \code{TRUE}, append the alpha column to the input
#'   data. If \code{FALSE}, return only \code{date}, \code{code}, \code{name},
#'   and the alpha column.
#' @param output Output type: \code{"tibble"} or \code{"data.frame"}.
#'
#' @return A tibble or data frame with an additional column \code{alpha025}.
#'
#' @export
#'
#' @importFrom dplyr arrange group_by mutate ungroup select
#' @importFrom tibble as_tibble
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha025(alpha_sim_data)
add_alpha025 <- function(mkt_data,
                         high_col    = "high",
                         close_col   = "close",
                         volume_col  = "volume",
                         vwap_col    = "vwap",
                         returns_col = "returns",
                         append      = TRUE,
                         output      = c("tibble", "data.frame")) {
  output <- match.arg(output)

  res <- mkt_data %>%
    dplyr::arrange(code, date) %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(
      .adv20   = ts_sum(.data[[volume_col]], 20) / 20,
      .inner25 = ((-1 * .data[[returns_col]]) * .adv20 * .data[[vwap_col]]) *
                 (.data[[high_col]] - .data[[close_col]])
    ) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(alpha025 = cs_rank(.inner25)) %>%
    dplyr::ungroup() %>%
    dplyr::select(-.adv20, -.inner25)

  if (!append) res <- res %>% dplyr::select(date, code, name, alpha025)
  if (output == "data.frame") as.data.frame(res) else tibble::as_tibble(res)
}
