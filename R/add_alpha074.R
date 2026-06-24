#' Add Alpha #074 Factor
#'
#' Computes the WorldQuant Alpha 074 factor comparing a cross-sectional rank of
#' close-adv30 rolling correlation against a rank of volume-correlated blended
#' high-vwap rank.
#'
#' @param mkt_data A long-format panel data frame or tibble with columns
#'   \code{date}, \code{code}, \code{name}, and required price/volume columns.
#' @param high_col Name of the high price column (default \code{"high"}).
#' @param close_col Name of the close price column (default \code{"close"}).
#' @param vwap_col Name of the vwap column (default \code{"vwap"}).
#' @param volume_col Name of the volume column (default \code{"volume"}).
#' @param append If \code{TRUE}, append the \code{alpha074} column to the input
#'   data frame. If \code{FALSE}, return only \code{date}, \code{code},
#'   \code{name}, and \code{alpha074}.
#' @param output Output format: \code{"tibble"} or \code{"data.frame"}.
#'
#' @return A data frame or tibble. When \code{append = TRUE}, the full input
#'   with an appended \code{alpha074} column is returned. When
#'   \code{append = FALSE}, only \code{date}, \code{code}, \code{name}, and
#'   \code{alpha074} are returned. The \code{alpha074} column is an integer
#'   (0 or -1).
#'
#' @details
#' Formula:
#' \code{(rank(corr(close, sma(adv30, 37), 15)) <
#'   rank(corr(rank(high*0.0261661 + vwap*(1-0.0261661)), rank(volume), 11))) * -1}
#'
#' @export
#' @importFrom dplyr arrange group_by ungroup mutate select
#' @importFrom tibble as_tibble
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha074(alpha_sim_data)
add_alpha074 <- function(mkt_data,
                         high_col   = "high",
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
      .adv30     = ts_sum(.data[[volume_col]], 30) / 30,
      .sma37_adv = ts_sum(.adv30, 37) / 37,
      .corr74a   = correlation(.data[[close_col]], .sma37_adv, 15),
      .mix74     = .data[[high_col]] * 0.0261661 + .data[[vwap_col]] * (1 - 0.0261661)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(
      .rk_mix74 = cs_rank(.mix74),
      .rk_v74   = cs_rank(.data[[volume_col]])
    ) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(.corr74b = correlation(.rk_mix74, .rk_v74, 11)) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(
      alpha074 = as.integer(cs_rank(.corr74a) < cs_rank(.corr74b)) * -1L
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(-.adv30, -.sma37_adv, -.corr74a, -.mix74,
                  -.rk_mix74, -.rk_v74, -.corr74b)

  if (!append) res <- res %>% dplyr::select(date, code, name, alpha074)

  if (output == "data.frame") as.data.frame(res) else tibble::as_tibble(res)
}
