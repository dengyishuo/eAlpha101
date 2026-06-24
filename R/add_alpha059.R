#' Add Alpha #059 Factor
#'
#' Computes a time-series rank of the linearly decayed rolling correlation between
#' industry-neutralized VWAP and 4-day average volume:
#' \code{-1 * ts_rank(decay_linear(corr(IndNeutralize(vwap, subindustry), adv4, 16), 8), 6)}.
#' If \code{industry_col} is \code{NULL}, the neutralization step is skipped.
#'
#' @param mkt_data A long-format panel data frame or tibble with columns
#'   \code{date}, \code{code}, \code{name}, and required price/volume columns.
#' @param vwap_col Character. Name of the VWAP column. Default is \code{"vwap"}.
#' @param volume_col Character. Name of the volume column. Default is \code{"volume"}.
#' @param industry_col Character or \code{NULL}. Name of the subindustry/industry column
#'   used for within-group demeaning. If \code{NULL} (default), no neutralization
#'   is applied.
#' @param append Logical. If \code{TRUE} (default), appends \code{alpha059} to
#'   \code{mkt_data}. If \code{FALSE}, returns only \code{date}, \code{code},
#'   \code{name}, and \code{alpha059}.
#' @param output Character. Output format: \code{"tibble"} (default) or
#'   \code{"data.frame"}.
#'
#' @return A data frame or tibble with an additional numeric column \code{alpha059}.
#' @export
#' @importFrom dplyr arrange group_by ungroup mutate select
#' @importFrom tibble as_tibble
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha059(alpha_sim_data)
add_alpha059 <- function(mkt_data,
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
      dplyr::mutate(.vwap_n59 = .data[[vwap_col]] - mean(.data[[vwap_col]], na.rm = TRUE)) %>%
      dplyr::ungroup()
  } else {
    res <- res %>% dplyr::mutate(.vwap_n59 = .data[[vwap_col]])
  }

  res <- res %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(
      .adv4_59 = ts_sum(.data[[volume_col]], 4) / 4,
      .corr59  = correlation(.vwap_n59, .adv4_59, 16),
      .dl59    = decay_linear(.corr59, 8),
      .tsr59   = ts_rank(.dl59, 6),
      alpha059 = -1 * .tsr59
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(-.vwap_n59, -.adv4_59, -.corr59, -.dl59, -.tsr59)

  if (!append) res <- res %>% dplyr::select(date, code, name, alpha059)
  if (output == "data.frame") as.data.frame(res) else tibble::as_tibble(res)
}
