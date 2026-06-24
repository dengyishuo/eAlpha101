#' Add Alpha #063 Factor
#'
#' Two-term factor: the cross-sectional rank of decayed delta of industry-neutralized
#' close minus the rank of decayed correlation between a weighted open/VWAP mix and
#' rolling average volume sum, multiplied by -1:
#' \code{(rank(decay_linear(delta(IndNeutralize(close, industry), 2), 8)) -
#'   rank(decay_linear(corr(vwap*0.318108+open*(1-0.318108), ts_sum(adv180,37), 14), 12))) * -1}.
#' If \code{industry_col} is \code{NULL}, the neutralization step is skipped.
#'
#' @param mkt_data A long-format panel data frame or tibble with columns
#'   \code{date}, \code{code}, \code{name}, and required price/volume columns.
#' @param close_col Character. Name of the close price column. Default is \code{"close"}.
#' @param open_col Character. Name of the open price column. Default is \code{"open"}.
#' @param vwap_col Character. Name of the VWAP column. Default is \code{"vwap"}.
#' @param volume_col Character. Name of the volume column. Default is \code{"volume"}.
#' @param industry_col Character or \code{NULL}. Name of the industry column used for
#'   within-group demeaning of close. If \code{NULL} (default), no neutralization
#'   is applied.
#' @param append Logical. If \code{TRUE} (default), appends \code{alpha063} to
#'   \code{mkt_data}. If \code{FALSE}, returns only \code{date}, \code{code},
#'   \code{name}, and \code{alpha063}.
#' @param output Character. Output format: \code{"tibble"} (default) or
#'   \code{"data.frame"}.
#'
#' @return A data frame or tibble with an additional numeric column \code{alpha063}.
#' @export
#' @importFrom dplyr arrange group_by ungroup mutate select
#' @importFrom tibble as_tibble
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha063(alpha_sim_data)
add_alpha063 <- function(mkt_data,
                         close_col    = "close",
                         open_col     = "open",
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
      dplyr::mutate(.close_n63 = .data[[close_col]] - mean(.data[[close_col]], na.rm = TRUE)) %>%
      dplyr::ungroup()
  } else {
    res <- res %>% dplyr::mutate(.close_n63 = .data[[close_col]])
  }

  res <- res %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(
      .d63a     = delta(.close_n63, 2),
      .dl63a    = decay_linear(.d63a, 8),
      .adv180   = ts_sum(.data[[volume_col]], 180) / 180,
      .tsadv37  = ts_sum(.adv180, 37),
      .mix63    = .data[[vwap_col]] * 0.318108 + .data[[open_col]] * (1 - 0.318108),
      .corr63   = correlation(.mix63, .tsadv37, 14),
      .dl63b    = decay_linear(.corr63, 12)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(
      alpha063 = (cs_rank(.dl63a) - cs_rank(.dl63b)) * -1
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(-.close_n63, -.d63a, -.dl63a, -.adv180, -.tsadv37, -.mix63, -.corr63, -.dl63b)

  if (!append) res <- res %>% dplyr::select(date, code, name, alpha063)
  if (output == "data.frame") as.data.frame(res) else tibble::as_tibble(res)
}
