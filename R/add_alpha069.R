#' Add Alpha #069 Factor
#'
#' Cross-sectional rank of the 5-day maximum of delta of industry-neutralized VWAP,
#' raised to the power of time-series rank of correlation between a weighted close/VWAP
#' mix and adv20, multiplied by -1:
#' \code{rank(ts_max(delta(IndNeutralize(vwap, industry), 3), 5))^
#'   ts_rank(corr(close*0.490655+vwap*(1-0.490655), adv20, 5), 9) * -1}.
#' If \code{industry_col} is \code{NULL}, neutralization is skipped.
#'
#' @param mkt_data A long-format panel data frame or tibble with columns
#'   \code{date}, \code{code}, \code{name}, and required price/volume columns.
#' @param close_col Character. Name of the close price column. Default is \code{"close"}.
#' @param vwap_col Character. Name of the VWAP column. Default is \code{"vwap"}.
#' @param volume_col Character. Name of the volume column. Default is \code{"volume"}.
#' @param industry_col Character or \code{NULL}. Name of the industry column used for
#'   within-group demeaning of VWAP. If \code{NULL} (default), no neutralization
#'   is applied.
#' @param append Logical. If \code{TRUE} (default), appends \code{alpha069} to
#'   \code{mkt_data}. If \code{FALSE}, returns only \code{date}, \code{code},
#'   \code{name}, and \code{alpha069}.
#' @param output Character. Output format: \code{"tibble"} (default) or
#'   \code{"data.frame"}.
#'
#' @return A data frame or tibble with an additional numeric column \code{alpha069}.
#' @export
#' @importFrom dplyr arrange group_by ungroup mutate select
#' @importFrom tibble as_tibble
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha069(alpha_sim_data)
add_alpha069 <- function(mkt_data,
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
      dplyr::mutate(.vwap_n69 = .data[[vwap_col]] - mean(.data[[vwap_col]], na.rm = TRUE)) %>%
      dplyr::ungroup()
  } else {
    res <- res %>% dplyr::mutate(.vwap_n69 = .data[[vwap_col]])
  }

  res <- res %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(
      .d69      = delta(.vwap_n69, 3),
      .mx69     = ts_max(.d69, 5),
      .adv20_69 = ts_sum(.data[[volume_col]], 20) / 20,
      .mix69    = .data[[close_col]] * 0.490655 + .data[[vwap_col]] * (1 - 0.490655),
      .corr69   = correlation(.mix69, .adv20_69, 5),
      .tsr69    = ts_rank(.corr69, 9)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(
      alpha069 = cs_rank(.mx69)^.tsr69 * -1
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(-.vwap_n69, -.d69, -.mx69, -.adv20_69, -.mix69, -.corr69, -.tsr69)

  if (!append) res <- res %>% dplyr::select(date, code, name, alpha069)
  if (output == "data.frame") as.data.frame(res) else tibble::as_tibble(res)
}
