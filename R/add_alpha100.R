#' Add Alpha #100 Factor
#'
#' Complex two-term signal scaled by volume/adv20 ratio:
#' \code{-(1.5*scale(neut_rank) - scale(neut_diff)) * volume/adv20},
#' where \code{neut_rank} is the pre-neutralized (double IndNeutralize by subindustry)
#' cross-sectional rank of the stochastic-volume product, and \code{neut_diff}
#' is the pre-neutralized (IndNeutralize by subindustry) difference between rolling
#' correlation of close with rank(adv20) and rank of ts_argmin(close, 30).
#' Both neutralized columns must be pre-computed and supplied.
#'
#' @param mkt_data A long-format panel data frame or tibble with columns
#'   \code{date}, \code{code}, \code{name}, and required price/volume columns.
#' @param volume_col Character. Name of the volume column. Default is \code{"volume"}.
#' @param close_col Character. Name of the close price column. Default is \code{"close"}.
#' @param neut_rank_col Character. Name of the pre-neutralized rank column
#'   (i.e., \code{IndNeutralize(IndNeutralize(rank(stochastic*volume), sub), sub)}
#'   computed externally). Default is \code{"neut_rank100"}.
#' @param neut_diff_col Character. Name of the pre-neutralized diff column
#'   (i.e., \code{IndNeutralize(corr(close, rank(adv20), 5) - rank(ts_argmin(close, 30)), sub)}
#'   computed externally). Default is \code{"neut_diff100"}.
#' @param append Logical. If \code{TRUE} (default), appends \code{alpha100} to
#'   \code{mkt_data}. If \code{FALSE}, returns only \code{date}, \code{code},
#'   \code{name}, and \code{alpha100}.
#' @param output Character. Output format: \code{"tibble"} (default) or
#'   \code{"data.frame"}.
#'
#' @return A data frame or tibble with an additional numeric column \code{alpha100}.
#' @export
#' @importFrom dplyr arrange group_by ungroup mutate select if_else
#' @importFrom tibble as_tibble
#'
#' @examples
#' \dontrun{  # requires pre-neutralized columns not in alpha_sim_data
#' data(alpha_sim_data)
#' # Pre-neutralize required columns with eFactorCraft::add_industry_neutralize()
#' # before calling add_alpha100()
#' result <- add_alpha100(alpha_sim_data)
#' }
add_alpha100 <- function(mkt_data,
                         volume_col    = "volume",
                         close_col     = "close",
                         neut_rank_col = "neut_rank100",
                         neut_diff_col = "neut_diff100",
                         append        = TRUE,
                         output        = c("tibble", "data.frame")) {
  output <- match.arg(output)

  res <- mkt_data %>%
    dplyr::arrange(code, date) %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(.adv20_100 = ts_sum(.data[[volume_col]], 20) / 20) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(
      .term1_100 = 1.5 * scale_alpha(.data[[neut_rank_col]]),
      .term2_100 = scale_alpha(.data[[neut_diff_col]]),
      .vr100     = .data[[volume_col]] /
                   dplyr::if_else(abs(.adv20_100) < 1e-8, 1e-8, .adv20_100),
      alpha100   = -(.term1_100 - .term2_100) * .vr100
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(-.adv20_100, -.term1_100, -.term2_100, -.vr100)

  if (!append) res <- res %>% dplyr::select(date, code, name, alpha100)
  if (output == "data.frame") as.data.frame(res) else tibble::as_tibble(res)
}
