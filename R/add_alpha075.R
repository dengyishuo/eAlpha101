#' Add Alpha #075 Factor
#'
#' Computes the WorldQuant Alpha 075 factor comparing the cross-sectional rank
#' of vwap-volume correlation against the rank of a rolling correlation between
#' ranked low and ranked adv50.
#'
#' @param mkt_data A long-format panel data frame or tibble with columns
#'   \code{date}, \code{code}, \code{name}, and required price/volume columns.
#' @param low_col Name of the low price column (default \code{"low"}).
#' @param vwap_col Name of the vwap column (default \code{"vwap"}).
#' @param volume_col Name of the volume column (default \code{"volume"}).
#' @param append If \code{TRUE}, append the \code{alpha075} column to the input
#'   data frame. If \code{FALSE}, return only \code{date}, \code{code},
#'   \code{name}, and \code{alpha075}.
#' @param output Output format: \code{"tibble"} or \code{"data.frame"}.
#'
#' @return A data frame or tibble. When \code{append = TRUE}, the full input
#'   with an appended \code{alpha075} column is returned. When
#'   \code{append = FALSE}, only \code{date}, \code{code}, \code{name}, and
#'   \code{alpha075} are returned. The \code{alpha075} column is an integer
#'   (0 or 1).
#'
#' @details
#' Formula:
#' \code{rank(corr(vwap, volume, 4)) < rank(corr(rank(low), rank(adv50), 12))}
#' Returns 0/1 integer.
#'
#' @export
#' @importFrom dplyr arrange group_by ungroup mutate select
#' @importFrom tibble as_tibble
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha075(alpha_sim_data)
add_alpha075 <- function(mkt_data,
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
      .adv50   = ts_sum(.data[[volume_col]], 50) / 50,
      .corr75a = correlation(.data[[vwap_col]], .data[[volume_col]], 4)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(
      .rk_l75   = cs_rank(.data[[low_col]]),
      .rk_adv75 = cs_rank(.adv50)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(.corr75b = correlation(.rk_l75, .rk_adv75, 12)) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(
      alpha075 = as.integer(cs_rank(.corr75a) < cs_rank(.corr75b))
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(-.adv50, -.corr75a, -.rk_l75, -.rk_adv75, -.corr75b)

  if (!append) res <- res %>% dplyr::select(date, code, name, alpha075)

  if (output == "data.frame") as.data.frame(res) else tibble::as_tibble(res)
}
