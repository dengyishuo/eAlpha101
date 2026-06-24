#' Add Alpha #070 Factor
#'
#' Cross-sectional rank of 1-day delta of VWAP raised to the power of time-series
#' rank of correlation between industry-neutralized close and adv50, multiplied by -1:
#' \code{rank(delta(vwap, 1))^ts_rank(corr(IndNeutralize(close, industry), adv50, 18), 18) * -1}.
#' If \code{industry_col} is \code{NULL}, neutralization is skipped.
#'
#' @param mkt_data A long-format panel data frame or tibble with columns
#'   \code{date}, \code{code}, \code{name}, and required price/volume columns.
#' @param close_col Character. Name of the close price column. Default is \code{"close"}.
#' @param vwap_col Character. Name of the VWAP column. Default is \code{"vwap"}.
#' @param volume_col Character. Name of the volume column. Default is \code{"volume"}.
#' @param industry_col Character or \code{NULL}. Name of the industry column used for
#'   within-group demeaning of close. If \code{NULL} (default), no neutralization
#'   is applied.
#' @param append Logical. If \code{TRUE} (default), appends \code{alpha070} to
#'   \code{mkt_data}. If \code{FALSE}, returns only \code{date}, \code{code},
#'   \code{name}, and \code{alpha070}.
#' @param output Character. Output format: \code{"tibble"} (default) or
#'   \code{"data.frame"}.
#'
#' @return A data frame or tibble with an additional numeric column \code{alpha070}.
#' @export
#' @importFrom dplyr arrange group_by ungroup mutate select
#' @importFrom tibble as_tibble
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha070(alpha_sim_data)
add_alpha070 <- function(mkt_data,
                         close_col    = "close",
                         vwap_col     = "vwap",
                         volume_col   = "volume",
                         industry_col = NULL,
                         append       = TRUE,
                         output       = c("tibble", "data.frame")) {
  output <- match.arg(output)

  res <- mkt_data %>% dplyr::arrange(code, date)

  if (!is.null(industry_col)) {
    res <- res %>%
      dplyr::group_by(date, .data[[industry_col]]) %>%
      dplyr::mutate(.close_n70 = .data[[close_col]] - mean(.data[[close_col]], na.rm = TRUE)) %>%
      dplyr::ungroup()
  } else {
    res <- res %>% dplyr::mutate(.close_n70 = .data[[close_col]])
  }

  res <- res %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(
      .dv70    = delta(.data[[vwap_col]], 1),
      .adv50   = ts_sum(.data[[volume_col]], 50) / 50,
      .corr70  = correlation(.close_n70, .adv50, 18),
      .tsr70   = ts_rank(.corr70, 18)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(
      alpha070 = cs_rank(.dv70)^.tsr70 * -1
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(-.close_n70, -.dv70, -.adv50, -.corr70, -.tsr70)

  if (!append) res <- res %>% dplyr::select(date, code, name, alpha070)
  if (output == "data.frame") as.data.frame(res) else tibble::as_tibble(res)
}
