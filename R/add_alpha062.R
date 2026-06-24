#' Add Alpha #062 Factor
#'
#' Computes the WorldQuant Alpha 062 factor comparing vwap-volume correlation
#' rank against a composite open/high/midpoint rank condition.
#'
#' @param mkt_data A long-format panel data frame or tibble with columns
#'   \code{date}, \code{code}, \code{name}, and required price/volume columns.
#' @param open_col Name of the open price column (default \code{"open"}).
#' @param high_col Name of the high price column (default \code{"high"}).
#' @param low_col Name of the low price column (default \code{"low"}).
#' @param vwap_col Name of the vwap column (default \code{"vwap"}).
#' @param volume_col Name of the volume column (default \code{"volume"}).
#' @param append If \code{TRUE}, append the \code{alpha062} column to the input
#'   data frame. If \code{FALSE}, return only \code{date}, \code{code},
#'   \code{name}, and \code{alpha062}.
#' @param output Output format: \code{"tibble"} or \code{"data.frame"}.
#'
#' @return A data frame or tibble. When \code{append = TRUE}, the full input
#'   with an appended \code{alpha062} column is returned. When
#'   \code{append = FALSE}, only \code{date}, \code{code}, \code{name}, and
#'   \code{alpha062} are returned. The \code{alpha062} column is an integer
#'   (0 or -1).
#'
#' @details
#' Formula:
#' \code{(rank(corr(vwap, sma(adv20, 22), 10)) <
#'   rank((rank(open) + rank(open)) < (rank((high+low)/2) + rank(high)))) * -1}
#'
#' @export
#' @importFrom dplyr arrange group_by ungroup mutate select
#' @importFrom tibble as_tibble
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha062(alpha_sim_data)
add_alpha062 <- function(mkt_data,
                         open_col   = "open",
                         high_col   = "high",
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
      .adv20     = ts_sum(.data[[volume_col]], 20) / 20,
      .sma22_adv = ts_sum(.adv20, 22) / 22,
      .corr62    = correlation(.data[[vwap_col]], .sma22_adv, 10)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(
      .rk_o62  = cs_rank(.data[[open_col]]),
      .rk_hl62 = cs_rank((.data[[high_col]] + .data[[low_col]]) / 2),
      .rk_h62  = cs_rank(.data[[high_col]]),
      .cond62  = (.rk_o62 + .rk_o62) < (.rk_hl62 + .rk_h62),
      .rk_c62  = cs_rank(as.numeric(.cond62)),
      .rk_cr62 = cs_rank(.corr62),
      alpha062 = as.integer(.rk_cr62 < .rk_c62) * -1L
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(-.adv20, -.sma22_adv, -.corr62, -.rk_o62, -.rk_hl62,
                  -.rk_h62, -.cond62, -.rk_c62, -.rk_cr62)

  if (!append) res <- res %>% dplyr::select(date, code, name, alpha062)

  if (output == "data.frame") as.data.frame(res) else tibble::as_tibble(res)
}
