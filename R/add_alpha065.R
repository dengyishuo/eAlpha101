#' Add Alpha #065 Factor
#'
#' Computes the WorldQuant Alpha 065 factor comparing a rolling correlation of
#' a blended open-vwap price with smoothed adv60 against open deviation from
#' its 14-day minimum.
#'
#' @param mkt_data A long-format panel data frame or tibble with columns
#'   \code{date}, \code{code}, \code{name}, and required price/volume columns.
#' @param open_col Name of the open price column (default \code{"open"}).
#' @param vwap_col Name of the vwap column (default \code{"vwap"}).
#' @param volume_col Name of the volume column (default \code{"volume"}).
#' @param append If \code{TRUE}, append the \code{alpha065} column to the input
#'   data frame. If \code{FALSE}, return only \code{date}, \code{code},
#'   \code{name}, and \code{alpha065}.
#' @param output Output format: \code{"tibble"} or \code{"data.frame"}.
#'
#' @return A data frame or tibble. When \code{append = TRUE}, the full input
#'   with an appended \code{alpha065} column is returned. When
#'   \code{append = FALSE}, only \code{date}, \code{code}, \code{name}, and
#'   \code{alpha065} are returned. The \code{alpha065} column is an integer
#'   (0 or -1).
#'
#' @details
#' Formula:
#' \code{(rank(corr(open*0.00817205 + vwap*(1-0.00817205),
#'   sma(adv60, 9), 6)) < rank(open - ts_min(open, 14))) * -1}
#'
#' @export
#' @importFrom dplyr arrange group_by ungroup mutate select
#' @importFrom tibble as_tibble
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha065(alpha_sim_data)
add_alpha065 <- function(mkt_data,
                         open_col   = "open",
                         vwap_col   = "vwap",
                         volume_col = "volume",
                         append     = TRUE,
                         output     = c("tibble", "data.frame")) {
  output <- match.arg(output)

  res <- mkt_data %>%
    dplyr::arrange(code, date) %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(
      .adv60    = ts_sum(.data[[volume_col]], 60) / 60,
      .sma9_adv = ts_sum(.adv60, 9) / 9,
      .mix65    = .data[[open_col]] * 0.00817205 + .data[[vwap_col]] * (1 - 0.00817205),
      .corr65   = correlation(.mix65, .sma9_adv, 6),
      .mn_o14   = ts_min(.data[[open_col]], 14)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(
      alpha065 = as.integer(
        cs_rank(.corr65) < cs_rank(.data[[open_col]] - .mn_o14)
      ) * -1L
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(-.adv60, -.sma9_adv, -.mix65, -.corr65, -.mn_o14)

  if (!append) res <- res %>% dplyr::select(date, code, name, alpha065)

  if (output == "data.frame") as.data.frame(res) else tibble::as_tibble(res)
}
