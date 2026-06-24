#' Add Alpha #097 Factor
#'
#' Cross-sectional rank of decayed delta of a pre-neutralized weighted low/VWAP mix,
#' minus time-series rank of decayed time-series rank of correlation between
#' ts_rank of low and ts_rank of adv60, multiplied by -1:
#' \code{(rank(decay_linear(delta(neut_mix, 3), 20)) -
#'   ts_rank(decay_linear(ts_rank(corr(ts_rank(low, 8), ts_rank(adv60, 17), 5), 19), 16), 7)) * -1}.
#' The neutralized mix column (IndNeutralize(low*0.721+vwap*(1-0.721), industry))
#' must be pre-computed and supplied via \code{neut_mix_col}.
#'
#' @param mkt_data A long-format panel data frame or tibble with columns
#'   \code{date}, \code{code}, \code{name}, and required price/volume columns.
#' @param low_col Character. Name of the low price column. Default is \code{"low"}.
#' @param volume_col Character. Name of the volume column. Default is \code{"volume"}.
#' @param neut_mix_col Character. Name of the pre-neutralized weighted price mix column
#'   (i.e., \code{IndNeutralize(low*0.721001+vwap*(1-0.721001), industry)} computed
#'   externally). Default is \code{"neut_mix97"}.
#' @param append Logical. If \code{TRUE} (default), appends \code{alpha097} to
#'   \code{mkt_data}. If \code{FALSE}, returns only \code{date}, \code{code},
#'   \code{name}, and \code{alpha097}.
#' @param output Character. Output format: \code{"tibble"} (default) or
#'   \code{"data.frame"}.
#'
#' @return A data frame or tibble with an additional numeric column \code{alpha097}.
#' @export
#' @importFrom dplyr arrange group_by ungroup mutate select
#' @importFrom tibble as_tibble
#'
#' @examples
#' \dontrun{  # requires pre-neutralized columns not in alpha_sim_data
#' data(alpha_sim_data)
#' # Pre-neutralize required columns with eFactorCraft::add_industry_neutralize()
#' # before calling add_alpha097()
#' result <- add_alpha097(alpha_sim_data)
#' }
add_alpha097 <- function(mkt_data,
                         low_col      = "low",
                         volume_col   = "volume",
                         neut_mix_col = "neut_mix97",
                         append       = TRUE,
                         output       = c("tibble", "data.frame")) {
  output <- match.arg(output)

  res <- mkt_data %>%
    dplyr::arrange(code, date) %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(
      .d97      = delta(.data[[neut_mix_col]], 3),
      .dl97a    = decay_linear(.d97, 20),
      .adv60_97 = ts_sum(.data[[volume_col]], 60) / 60,
      .tsr_l8   = ts_rank(.data[[low_col]], 8),
      .tsr_adv17 = ts_rank(.adv60_97, 17),
      .corr97   = correlation(.tsr_l8, .tsr_adv17, 5),
      .tsr97b   = ts_rank(.corr97, 19),
      .dl97b    = decay_linear(.tsr97b, 16),
      .tsr97c   = ts_rank(.dl97b, 7)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(
      .rk97a   = cs_rank(.dl97a),
      alpha097 = (.rk97a - .tsr97c) * -1
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(-.d97, -.dl97a, -.adv60_97, -.tsr_l8, -.tsr_adv17, -.corr97, -.tsr97b, -.dl97b, -.tsr97c, -.rk97a)

  if (!append) res <- res %>% dplyr::select(date, code, name, alpha097)
  if (output == "data.frame") as.data.frame(res) else tibble::as_tibble(res)
}
