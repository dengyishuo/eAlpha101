#' Add Alpha #078 Factor
#'
#' Computes the WorldQuant Alpha 078 factor as a cross-sectional rank raised
#' to the power of another cross-sectional rank, both derived from rolling
#' correlations involving blended price-vwap and volume signals.
#'
#' @param mkt_data A long-format panel data frame or tibble with columns
#'   \code{date}, \code{code}, \code{name}, and required price/volume columns.
#' @param low_col Name of the low price column (default \code{"low"}).
#' @param vwap_col Name of the vwap column (default \code{"vwap"}).
#' @param volume_col Name of the volume column (default \code{"volume"}).
#' @param append If \code{TRUE}, append the \code{alpha078} column to the input
#'   data frame. If \code{FALSE}, return only \code{date}, \code{code},
#'   \code{name}, and \code{alpha078}.
#' @param output Output format: \code{"tibble"} or \code{"data.frame"}.
#'
#' @return A data frame or tibble. When \code{append = TRUE}, the full input
#'   with an appended \code{alpha078} column is returned. When
#'   \code{append = FALSE}, only \code{date}, \code{code}, \code{name}, and
#'   \code{alpha078} are returned.
#'
#' @details
#' Formula:
#' \code{rank(corr(sma(low*0.352233 + vwap*(1-0.352233), 20),
#'   sma(adv40, 20), 7))^rank(corr(rank(vwap), rank(volume), 6))}
#'
#' @export
#' @importFrom dplyr arrange group_by ungroup mutate select
#' @importFrom tibble as_tibble
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha078(alpha_sim_data)
add_alpha078 <- function(mkt_data,
                         low_col    = "low",
                         vwap_col   = "vwap",
                         volume_col = "volume",
                         append     = TRUE,
                         output     = c("tibble", "data.frame")) {
  output <- match.arg(output)

  res <- mkt_data %>%
    dplyr::arrange(code, date) %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(
      .adv40     = ts_sum(.data[[volume_col]], 40) / 40,
      .mix78     = .data[[low_col]] * 0.352233 + .data[[vwap_col]] * (1 - 0.352233),
      .sma20_mix = ts_sum(.mix78, 20) / 20,
      .sma20_adv = ts_sum(.adv40, 20) / 20,
      .corr78a   = correlation(.sma20_mix, .sma20_adv, 7)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(
      .rk_vw78 = cs_rank(.data[[vwap_col]]),
      .rk_v78  = cs_rank(.data[[volume_col]])
    ) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(.corr78b = correlation(.rk_vw78, .rk_v78, 6)) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(
      alpha078 = cs_rank(.corr78a)^cs_rank(.corr78b)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(-.adv40, -.mix78, -.sma20_mix, -.sma20_adv, -.corr78a,
                  -.rk_vw78, -.rk_v78, -.corr78b)

  if (!append) res <- res %>% dplyr::select(date, code, name, alpha078)

  if (output == "data.frame") as.data.frame(res) else tibble::as_tibble(res)
}
