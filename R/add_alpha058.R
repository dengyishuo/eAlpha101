#' Add Alpha #058 Factor
#'
#' Computes a time-series rank of the linearly decayed rolling correlation between
#' industry-neutralized VWAP and volume:
#' \code{-1 * ts_rank(decay_linear(corr(IndNeutralize(vwap, sector), volume, 4), 8), 6)}.
#' If \code{industry_col} is \code{NULL}, the neutralization step is skipped.
#'
#' @param mkt_data A long-format panel data frame or tibble with columns
#'   \code{date}, \code{code}, \code{name}, and required price/volume columns.
#' @param vwap_col Character. Name of the VWAP column. Default is \code{"vwap"}.
#' @param volume_col Character. Name of the volume column. Default is \code{"volume"}.
#' @param industry_col Character or \code{NULL}. Name of the sector/industry column
#'   used for within-group demeaning. If \code{NULL} (default), no neutralization
#'   is applied.
#' @param append Logical. If \code{TRUE} (default), appends \code{alpha058} to
#'   \code{mkt_data}. If \code{FALSE}, returns only \code{date}, \code{code},
#'   \code{name}, and \code{alpha058}.
#' @param output Character. Output format: \code{"tibble"} (default) or
#'   \code{"data.frame"}.
#'
#' @return A data frame or tibble with an additional numeric column \code{alpha058}.
#' @export
#' @importFrom dplyr arrange group_by ungroup mutate select
#' @importFrom tibble as_tibble
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha058(alpha_sim_data)
add_alpha058 <- function(mkt_data,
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
      dplyr::mutate(.vwap_n58 = .data[[vwap_col]] - mean(.data[[vwap_col]], na.rm = TRUE)) %>%
      dplyr::ungroup()
  } else {
    res <- res %>% dplyr::mutate(.vwap_n58 = .data[[vwap_col]])
  }

  res <- res %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(
      .corr58 = correlation(.vwap_n58, .data[[volume_col]], 4),
      .dl58   = decay_linear(.corr58, 8),
      .tsr58  = ts_rank(.dl58, 6),
      alpha058 = -1 * .tsr58
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(-.vwap_n58, -.corr58, -.dl58, -.tsr58)

  if (!append) res <- res %>% dplyr::select(date, code, name, alpha058)
  if (output == "data.frame") as.data.frame(res) else tibble::as_tibble(res)
}
