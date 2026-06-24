#' Add Alpha #079 Factor
#'
#' Cross-sectional rank of the delta of industry-neutralized close raised to the
#' power of time-series rank of correlation between a weighted close/VWAP mix and
#' adv40, multiplied by -1 (simplified from the original with integer window parameters):
#' \code{rank(delta(IndNeutralize(close*0.60733+open*(1-0.60733), industry), 1))^
#'   ts_rank(corr(ts_rank(close, 3), ts_rank(adv150, 9), 14), 13) * -1}.
#' If \code{industry_col} is \code{NULL}, neutralization is skipped.
#'
#' @param mkt_data A long-format panel data frame or tibble with columns
#'   \code{date}, \code{code}, \code{name}, and required price/volume columns.
#' @param close_col Character. Name of the close price column. Default is \code{"close"}.
#' @param open_col Character. Name of the open price column. Default is \code{"open"}.
#' @param volume_col Character. Name of the volume column. Default is \code{"volume"}.
#' @param industry_col Character or \code{NULL}. Name of the industry column used for
#'   within-group demeaning of the weighted price mix. If \code{NULL} (default),
#'   no neutralization is applied.
#' @param append Logical. If \code{TRUE} (default), appends \code{alpha079} to
#'   \code{mkt_data}. If \code{FALSE}, returns only \code{date}, \code{code},
#'   \code{name}, and \code{alpha079}.
#' @param output Character. Output format: \code{"tibble"} (default) or
#'   \code{"data.frame"}.
#'
#' @return A data frame or tibble with an additional numeric column \code{alpha079}.
#' @export
#' @importFrom dplyr arrange group_by ungroup mutate select
#' @importFrom tibble as_tibble
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha079(alpha_sim_data)
add_alpha079 <- function(mkt_data,
                         close_col    = "close",
                         open_col     = "open",
                         volume_col   = "volume",
                         industry_col = NULL,
                         append       = TRUE,
                         output       = c("tibble", "data.frame")) {
  output <- match.arg(output)

  res <- mkt_data %>%
    dplyr::arrange(code, date) %>%
    dplyr::mutate(.mix79 = .data[[close_col]] * 0.60733 + .data[[open_col]] * (1 - 0.60733))

  if (!is.null(industry_col)) {
    res <- res %>%
      dplyr::group_by(date, .data[[industry_col]]) %>%
      dplyr::mutate(.mix_n79 = .mix79 - mean(.mix79, na.rm = TRUE)) %>%
      dplyr::ungroup()
  } else {
    res <- res %>% dplyr::mutate(.mix_n79 = .mix79)
  }

  res <- res %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(
      .d79      = delta(.mix_n79, 1),
      .adv150   = ts_sum(.data[[volume_col]], 150) / 150,
      .tsr_c3   = ts_rank(.data[[close_col]], 3),
      .tsr_adv9 = ts_rank(.adv150, 9),
      .corr79   = correlation(.tsr_c3, .tsr_adv9, 14),
      .tsr79    = ts_rank(.corr79, 13)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(
      alpha079 = cs_rank(.d79)^.tsr79 * -1
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(-.mix79, -.mix_n79, -.d79, -.adv150, -.tsr_c3, -.tsr_adv9, -.corr79, -.tsr79)

  if (!append) res <- res %>% dplyr::select(date, code, name, alpha079)
  if (output == "data.frame") as.data.frame(res) else tibble::as_tibble(res)
}
