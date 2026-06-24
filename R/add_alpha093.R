#' Add Alpha #093 Factor
#'
#' Time-series rank of decayed correlation between pre-neutralized VWAP and adv81,
#' divided by cross-sectional rank of decayed delta of a weighted close/VWAP mix:
#' \code{ts_rank(decay_linear(corr(neut_vwap, adv81, 17), 20), 8) /
#'   rank(decay_linear(delta(close*0.524434+vwap*(1-0.524434), 3), 16))}.
#' The neutralized VWAP column (IndNeutralize by industry) must be pre-computed
#' and supplied via \code{neut_vwap_col}.
#'
#' @param mkt_data A long-format panel data frame or tibble with columns
#'   \code{date}, \code{code}, \code{name}, and required price/volume columns.
#' @param close_col Character. Name of the close price column. Default is \code{"close"}.
#' @param vwap_col Character. Name of the VWAP column. Default is \code{"vwap"}.
#' @param volume_col Character. Name of the volume column. Default is \code{"volume"}.
#' @param neut_vwap_col Character. Name of the pre-neutralized VWAP column
#'   (i.e., \code{IndNeutralize(vwap, industry)} computed externally).
#'   Default is \code{"neut_vwap"}.
#' @param append Logical. If \code{TRUE} (default), appends \code{alpha093} to
#'   \code{mkt_data}. If \code{FALSE}, returns only \code{date}, \code{code},
#'   \code{name}, and \code{alpha093}.
#' @param output Character. Output format: \code{"tibble"} (default) or
#'   \code{"data.frame"}.
#'
#' @return A data frame or tibble with an additional numeric column \code{alpha093}.
#' @export
#' @importFrom dplyr arrange group_by ungroup mutate select if_else
#' @importFrom tibble as_tibble
#'
#' @examples
#' \dontrun{  # requires pre-neutralized columns not in alpha_sim_data
#' data(alpha_sim_data)
#' # Pre-neutralize required columns with eFactorCraft::add_industry_neutralize()
#' # before calling add_alpha093()
#' result <- add_alpha093(alpha_sim_data)
#' }
add_alpha093 <- function(mkt_data,
                         close_col     = "close",
                         vwap_col      = "vwap",
                         volume_col    = "volume",
                         neut_vwap_col = "neut_vwap",
                         append        = TRUE,
                         output        = c("tibble", "data.frame")) {
  output <- match.arg(output)

  res <- mkt_data %>%
    dplyr::arrange(code, date) %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(
      .adv81_93 = ts_sum(.data[[volume_col]], 81) / 81,
      .corr93   = correlation(.data[[neut_vwap_col]], .adv81_93, 17),
      .dl93a    = decay_linear(.corr93, 20),
      .tsr93    = ts_rank(.dl93a, 8),
      .mix93    = .data[[close_col]] * 0.524434 + .data[[vwap_col]] * (1 - 0.524434),
      .d93      = delta(.mix93, 3),
      .dl93b    = decay_linear(.d93, 16)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(
      .rk93b   = cs_rank(.dl93b),
      alpha093 = .tsr93 / dplyr::if_else(abs(.rk93b) < 1e-8, 1e-8, .rk93b)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(-.adv81_93, -.corr93, -.dl93a, -.tsr93, -.mix93, -.d93, -.dl93b, -.rk93b)

  if (!append) res <- res %>% dplyr::select(date, code, name, alpha093)
  if (output == "data.frame") as.data.frame(res) else tibble::as_tibble(res)
}
