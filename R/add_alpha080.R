#' Add Alpha #080 Factor
#'
#' Cross-sectional rank of delta of industry-neutralized open raised to the power
#' of time-series rank of correlation between high and volume, multiplied by -1:
#' \code{rank(delta(IndNeutralize(open*0.868128+high*(1-0.868128), industry), 1))^
#'   ts_rank(corr(high, adv10, 5), 5) * -1}.
#' If \code{industry_col} is \code{NULL}, neutralization is skipped.
#'
#' @param mkt_data A long-format panel data frame or tibble with columns
#'   \code{date}, \code{code}, \code{name}, and required price/volume columns.
#' @param open_col Character. Name of the open price column. Default is \code{"open"}.
#' @param high_col Character. Name of the high price column. Default is \code{"high"}.
#' @param volume_col Character. Name of the volume column. Default is \code{"volume"}.
#' @param industry_col Character or \code{NULL}. Name of the industry column used for
#'   within-group demeaning of the weighted open/high mix. If \code{NULL} (default),
#'   no neutralization is applied.
#' @param append Logical. If \code{TRUE} (default), appends \code{alpha080} to
#'   \code{mkt_data}. If \code{FALSE}, returns only \code{date}, \code{code},
#'   \code{name}, and \code{alpha080}.
#' @param output Character. Output format: \code{"tibble"} (default) or
#'   \code{"data.frame"}.
#'
#' @return A data frame or tibble with an additional numeric column \code{alpha080}.
#' @export
#' @importFrom dplyr arrange group_by ungroup mutate select
#' @importFrom tibble as_tibble
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha080(alpha_sim_data)
add_alpha080 <- function(mkt_data,
                         open_col     = "open",
                         high_col     = "high",
                         volume_col   = "volume",
                         industry_col = NULL,
                         append       = TRUE,
                         output       = c("tibble", "data.frame")) {
  output <- match.arg(output)

  res <- mkt_data %>%
    dplyr::arrange(code, date) %>%
    dplyr::mutate(.mix80 = .data[[open_col]] * 0.868128 + .data[[high_col]] * (1 - 0.868128))

  if (!is.null(industry_col)) {
    res <- res %>%
      dplyr::group_by(date, .data[[industry_col]]) %>%
      dplyr::mutate(.mix_n80 = .mix80 - mean(.mix80, na.rm = TRUE)) %>%
      dplyr::ungroup()
  } else {
    res <- res %>% dplyr::mutate(.mix_n80 = .mix80)
  }

  res <- res %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(
      .d80     = delta(.mix_n80, 1),
      .adv10   = ts_sum(.data[[volume_col]], 10) / 10,
      .corr80  = correlation(.data[[high_col]], .adv10, 5),
      .tsr80   = ts_rank(.corr80, 5)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(
      alpha080 = cs_rank(.d80)^.tsr80 * -1
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(-.mix80, -.mix_n80, -.d80, -.adv10, -.corr80, -.tsr80)

  if (!append) res <- res %>% dplyr::select(date, code, name, alpha080)
  if (output == "data.frame") as.data.frame(res) else tibble::as_tibble(res)
}
