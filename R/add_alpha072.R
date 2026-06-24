#' Add Alpha #072 Factor
#'
#' Computes the WorldQuant Alpha 072 factor as the ratio of two cross-sectional
#' ranks of decay-linear correlation signals relating price-volume relationships.
#'
#' @param mkt_data A long-format panel data frame or tibble with columns
#'   \code{date}, \code{code}, \code{name}, and required price/volume columns.
#' @param high_col Name of the high price column (default \code{"high"}).
#' @param low_col Name of the low price column (default \code{"low"}).
#' @param vwap_col Name of the vwap column (default \code{"vwap"}).
#' @param volume_col Name of the volume column (default \code{"volume"}).
#' @param append If \code{TRUE}, append the \code{alpha072} column to the input
#'   data frame. If \code{FALSE}, return only \code{date}, \code{code},
#'   \code{name}, and \code{alpha072}.
#' @param output Output format: \code{"tibble"} or \code{"data.frame"}.
#'
#' @return A data frame or tibble. When \code{append = TRUE}, the full input
#'   with an appended \code{alpha072} column is returned. When
#'   \code{append = FALSE}, only \code{date}, \code{code}, \code{name}, and
#'   \code{alpha072} are returned.
#'
#' @details
#' Formula:
#' \code{rank(decay_linear(corr((high+low)/2, adv40, 9), 10)) /
#'   rank(decay_linear(corr(ts_rank(vwap, 4), ts_rank(volume, 19), 7), 3))}
#'
#' @export
#' @importFrom dplyr arrange group_by ungroup mutate select
#' @importFrom tibble as_tibble
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha072(alpha_sim_data)
add_alpha072 <- function(mkt_data,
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
      .adv40   = ts_sum(.data[[volume_col]], 40) / 40,
      .hl2_72  = (.data[[high_col]] + .data[[low_col]]) / 2,
      .corr72a = correlation(.hl2_72, .adv40, 9),
      .dl72a   = decay_linear(.corr72a, 10),
      .tsr_vw4 = ts_rank(.data[[vwap_col]], 4),
      .tsr_v19 = ts_rank(.data[[volume_col]], 19),
      .corr72b = correlation(.tsr_vw4, .tsr_v19, 7),
      .dl72b   = decay_linear(.corr72b, 3)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(
      alpha072 = cs_rank(.dl72a) / cs_rank(.dl72b)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(-.adv40, -.hl2_72, -.corr72a, -.dl72a,
                  -.tsr_vw4, -.tsr_v19, -.corr72b, -.dl72b)

  if (!append) res <- res %>% dplyr::select(date, code, name, alpha072)

  if (output == "data.frame") as.data.frame(res) else tibble::as_tibble(res)
}
