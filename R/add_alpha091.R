#' Add Alpha #091 Factor
#'
#' Difference between time-series rank of doubly-decayed correlation of
#' pre-neutralized close with volume, and rank of decayed correlation of VWAP
#' with adv30, multiplied by -1:
#' \code{(ts_rank(decay_linear(decay_linear(corr(neut_close, volume, 10), 16), 4), 5) -
#'   rank(decay_linear(corr(vwap, adv30, 4), 3))) * -1}.
#' The neutralized close column (IndNeutralize by industry) must be pre-computed
#' and supplied via \code{neut_close_col}.
#'
#' @param mkt_data A long-format panel data frame or tibble with columns
#'   \code{date}, \code{code}, \code{name}, and required price/volume columns.
#' @param vwap_col Character. Name of the VWAP column. Default is \code{"vwap"}.
#' @param volume_col Character. Name of the volume column. Default is \code{"volume"}.
#' @param neut_close_col Character. Name of the pre-neutralized close price column
#'   (i.e., \code{IndNeutralize(close, industry)} computed externally).
#'   Default is \code{"neut_close"}.
#' @param append Logical. If \code{TRUE} (default), appends \code{alpha091} to
#'   \code{mkt_data}. If \code{FALSE}, returns only \code{date}, \code{code},
#'   \code{name}, and \code{alpha091}.
#' @param output Character. Output format: \code{"tibble"} (default) or
#'   \code{"data.frame"}.
#'
#' @return A data frame or tibble with an additional numeric column \code{alpha091}.
#' @export
#' @importFrom dplyr arrange group_by ungroup mutate select
#' @importFrom tibble as_tibble
#'
#' @examples
#' \dontrun{  # requires pre-neutralized columns not in alpha_sim_data
#' data(alpha_sim_data)
#' # Pre-neutralize required columns with eFactorCraft::add_industry_neutralize()
#' # before calling add_alpha091()
#' result <- add_alpha091(alpha_sim_data)
#' }
add_alpha091 <- function(mkt_data,
                         vwap_col        = "vwap",
                         volume_col      = "volume",
                         neut_close_col  = "neut_close",
                         append          = TRUE,
                         output          = c("tibble", "data.frame")) {
  output <- match.arg(output)

  res <- mkt_data %>%
    dplyr::arrange(code, date) %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(
      .corr91a  = correlation(.data[[neut_close_col]], .data[[volume_col]], 10),
      .dl91_1   = decay_linear(.corr91a, 16),
      .dl91_2   = decay_linear(.dl91_1, 4),
      .tsr91    = ts_rank(.dl91_2, 5),
      .adv30_91 = ts_sum(.data[[volume_col]], 30) / 30,
      .corr91b  = correlation(.data[[vwap_col]], .adv30_91, 4),
      .dl91b    = decay_linear(.corr91b, 3)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(
      .rk91b   = cs_rank(.dl91b),
      alpha091 = (.tsr91 - .rk91b) * -1
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(-.corr91a, -.dl91_1, -.dl91_2, -.tsr91, -.adv30_91, -.corr91b, -.dl91b, -.rk91b)

  if (!append) res <- res %>% dplyr::select(date, code, name, alpha091)
  if (output == "data.frame") as.data.frame(res) else tibble::as_tibble(res)
}
