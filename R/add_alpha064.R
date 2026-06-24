#' Add Alpha #064 Factor
#'
#' Computes the WorldQuant Alpha 064 factor comparing a rolling correlation of
#' blended price with adv120 against a delta of a blended price-vwap series.
#'
#' @param mkt_data A long-format panel data frame or tibble with columns
#'   \code{date}, \code{code}, \code{name}, and required price/volume columns.
#' @param open_col Name of the open price column (default \code{"open"}).
#' @param high_col Name of the high price column (default \code{"high"}).
#' @param low_col Name of the low price column (default \code{"low"}).
#' @param vwap_col Name of the vwap column (default \code{"vwap"}).
#' @param volume_col Name of the volume column (default \code{"volume"}).
#' @param append If \code{TRUE}, append the \code{alpha064} column to the input
#'   data frame. If \code{FALSE}, return only \code{date}, \code{code},
#'   \code{name}, and \code{alpha064}.
#' @param output Output format: \code{"tibble"} or \code{"data.frame"}.
#'
#' @return A data frame or tibble. When \code{append = TRUE}, the full input
#'   with an appended \code{alpha064} column is returned. When
#'   \code{append = FALSE}, only \code{date}, \code{code}, \code{name}, and
#'   \code{alpha064} are returned. The \code{alpha064} column is an integer
#'   (0 or -1).
#'
#' @details
#' Formula:
#' \code{(rank(corr(sma(open*0.178404 + low*(1-0.178404), 13),
#'   sma(adv120, 13), 17)) <
#'   rank(delta((high+low)/2*0.178404 + vwap*(1-0.178404), 4))) * -1}
#'
#' @export
#' @importFrom dplyr arrange group_by ungroup mutate select
#' @importFrom tibble as_tibble
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha064(alpha_sim_data)
add_alpha064 <- function(mkt_data,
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
      .adv120  = ts_sum(.data[[volume_col]], 120) / 120,
      .mix64a  = .data[[open_col]] * 0.178404 + .data[[low_col]] * (1 - 0.178404),
      .sma13a  = ts_sum(.mix64a, 13) / 13,
      .sma13b  = ts_sum(.adv120, 13) / 13,
      .corr64  = correlation(.sma13a, .sma13b, 17),
      .mix64b  = (.data[[high_col]] + .data[[low_col]]) / 2 * 0.178404 +
                 .data[[vwap_col]] * (1 - 0.178404),
      .d64b    = delta(.mix64b, 4)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(
      alpha064 = as.integer(cs_rank(.corr64) < cs_rank(.d64b)) * -1L
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(-.adv120, -.mix64a, -.sma13a, -.sma13b, -.corr64, -.mix64b, -.d64b)

  if (!append) res <- res %>% dplyr::select(date, code, name, alpha064)

  if (output == "data.frame") as.data.frame(res) else tibble::as_tibble(res)
}
