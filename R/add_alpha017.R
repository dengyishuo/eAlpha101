#' Add Alpha017 Factor
#'
#' @title Add Alpha017 Factor
#'
#' @description
#' Computes WorldQuant Alpha101 Alpha017:
#' \code{-1 * rank(ts_rank(close, 10)) * rank(delta(delta(close, 1), 1)) *
#' rank(ts_rank(volume / adv20, 5))}.
#' Combines time-series rank of close, second-order delta of close, and
#' time-series rank of volume relative to 20-day average volume.
#'
#' @param mkt_data A long-format panel data frame or tibble with columns
#'   \code{date}, \code{code}, \code{name}, and required price/volume columns.
#' @param close_col Name of the close price column (default \code{"close"}).
#' @param volume_col Name of the volume column (default \code{"volume"}).
#' @param append Logical. If \code{TRUE}, append the alpha column to the input
#'   data. If \code{FALSE}, return only \code{date}, \code{code}, \code{name},
#'   and the alpha column.
#' @param output Output type: \code{"tibble"} or \code{"data.frame"}.
#'
#' @return A tibble or data frame with an additional column \code{alpha017}.
#'
#' @export
#'
#' @importFrom dplyr arrange group_by mutate ungroup select
#' @importFrom tibble as_tibble
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha017(alpha_sim_data)
add_alpha017 <- function(mkt_data,
                         close_col = "close",
                         volume_col = "volume",
                         append = TRUE,
                         output = c("tibble", "data.frame")) {
  output <- match.arg(output)

  res <- mkt_data %>%
    dplyr::arrange(code, date) %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(
      .adv20   = ts_sum(.data[[volume_col]], 20) / 20,
      .tsr_c10 = ts_rank(.data[[close_col]], 10),
      .dd_c    = delta(delta(.data[[close_col]], 1), 1),
      .vr17    = .data[[volume_col]] / .adv20,
      .tsr_vr5 = ts_rank(.vr17, 5)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(
      alpha017 = -1 * cs_rank(.tsr_c10) * cs_rank(.dd_c) * cs_rank(.tsr_vr5)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(-.adv20, -.tsr_c10, -.dd_c, -.vr17, -.tsr_vr5)

  if (!append) res <- res %>% dplyr::select(date, code, name, alpha017)
  if (output == "data.frame") as.data.frame(res) else tibble::as_tibble(res)
}
