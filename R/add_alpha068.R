#' Add Alpha #068 Factor
#'
#' Computes the WorldQuant Alpha 068 factor comparing a time-series rank of
#' the rolling correlation between high rank and adv15 rank against a
#' cross-sectional rank of a one-day delta of a blended close-low price.
#'
#' @param mkt_data A long-format panel data frame or tibble with columns
#'   \code{date}, \code{code}, \code{name}, and required price/volume columns.
#' @param high_col Name of the high price column (default \code{"high"}).
#' @param close_col Name of the close price column (default \code{"close"}).
#' @param low_col Name of the low price column (default \code{"low"}).
#' @param volume_col Name of the volume column (default \code{"volume"}).
#' @param append If \code{TRUE}, append the \code{alpha068} column to the input
#'   data frame. If \code{FALSE}, return only \code{date}, \code{code},
#'   \code{name}, and \code{alpha068}.
#' @param output Output format: \code{"tibble"} or \code{"data.frame"}.
#'
#' @return A data frame or tibble. When \code{append = TRUE}, the full input
#'   with an appended \code{alpha068} column is returned. When
#'   \code{append = FALSE}, only \code{date}, \code{code}, \code{name}, and
#'   \code{alpha068} are returned. The \code{alpha068} column is an integer
#'   (0 or -1).
#'
#' @details
#' Formula:
#' \code{(ts_rank(corr(rank(high), rank(adv15), 9), 14) <
#'   rank(delta(close*0.518371 + low*(1-0.518371), 1))) * -1}
#'
#' @export
#' @importFrom dplyr arrange group_by ungroup mutate select
#' @importFrom tibble as_tibble
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha068(alpha_sim_data)
add_alpha068 <- function(mkt_data,
                         high_col   = "high",
                         close_col  = "close",
                         low_col    = "low",
                         volume_col = "volume",
                         append     = TRUE,
                         output     = c("tibble", "data.frame")) {
  output <- match.arg(output)

  res <- mkt_data %>%
    dplyr::arrange(code, date) %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(.adv15 = ts_sum(.data[[volume_col]], 15) / 15) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(
      .rk_h68   = cs_rank(.data[[high_col]]),
      .rk_adv68 = cs_rank(.adv15)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(
      .corr68 = correlation(.rk_h68, .rk_adv68, 9),
      .tsr68  = ts_rank(.corr68, 14),
      .mix68  = .data[[close_col]] * 0.518371 + .data[[low_col]] * (1 - 0.518371),
      .d68    = delta(.mix68, 1)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(
      alpha068 = as.integer(.tsr68 < cs_rank(.d68)) * -1L
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(-.adv15, -.rk_h68, -.rk_adv68, -.corr68, -.tsr68, -.mix68, -.d68)

  if (!append) res <- res %>% dplyr::select(date, code, name, alpha068)

  if (output == "data.frame") as.data.frame(res) else tibble::as_tibble(res)
}
