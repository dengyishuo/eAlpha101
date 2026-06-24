#' Add Alpha #087 Factor
#'
#' Maximum of two terms multiplied by -1: the cross-sectional rank of a decayed
#' delta of a weighted close/VWAP mix, and the time-series rank of a decayed
#' absolute correlation between pre-neutralized adv81 and close:
#' \code{max(rank(decay_linear(delta(close*0.369701+vwap*(1-0.369701), 1), 3)),
#'   ts_rank(decay_linear(abs(corr(neut_adv81, close, 13)), 5), 15)) * -1}.
#' The neutralized adv81 column (IndNeutralize by industry) must be pre-computed
#' and supplied via \code{neut_adv81_col}.
#'
#' @param mkt_data A long-format panel data frame or tibble with columns
#'   \code{date}, \code{code}, \code{name}, and required price/volume columns.
#' @param close_col Character. Name of the close price column. Default is \code{"close"}.
#' @param vwap_col Character. Name of the VWAP column. Default is \code{"vwap"}.
#' @param neut_adv81_col Character. Name of the pre-neutralized 81-day average volume
#'   column (i.e., \code{IndNeutralize(adv81, industry)} computed externally).
#'   Default is \code{"neut_adv81"}.
#' @param append Logical. If \code{TRUE} (default), appends \code{alpha087} to
#'   \code{mkt_data}. If \code{FALSE}, returns only \code{date}, \code{code},
#'   \code{name}, and \code{alpha087}.
#' @param output Character. Output format: \code{"tibble"} (default) or
#'   \code{"data.frame"}.
#'
#' @return A data frame or tibble with an additional numeric column \code{alpha087}.
#' @export
#' @importFrom dplyr arrange group_by ungroup mutate select
#' @importFrom tibble as_tibble
#'
#' @examples
#' \dontrun{  # requires pre-neutralized columns not in alpha_sim_data
#' data(alpha_sim_data)
#' # Pre-neutralize required columns with eFactorCraft::add_industry_neutralize()
#' # before calling add_alpha087()
#' result <- add_alpha087(alpha_sim_data)
#' }
add_alpha087 <- function(mkt_data,
                         close_col      = "close",
                         vwap_col       = "vwap",
                         neut_adv81_col = "neut_adv81",
                         append         = TRUE,
                         output         = c("tibble", "data.frame")) {
  output <- match.arg(output)

  res <- mkt_data %>%
    dplyr::arrange(code, date) %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(
      .mix87   = .data[[close_col]] * 0.369701 + .data[[vwap_col]] * (1 - 0.369701),
      .d87     = delta(.mix87, 1),
      .dl87a   = decay_linear(.d87, 3),
      .corr87  = correlation(.data[[neut_adv81_col]], .data[[close_col]], 13),
      .dl87b   = decay_linear(abs(.corr87), 5),
      .tsr87b  = ts_rank(.dl87b, 15)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(
      .rk87a   = cs_rank(.dl87a),
      alpha087 = pmax(.rk87a, .tsr87b, na.rm = TRUE) * -1
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(-.mix87, -.d87, -.dl87a, -.corr87, -.dl87b, -.tsr87b, -.rk87a)

  if (!append) res <- res %>% dplyr::select(date, code, name, alpha087)
  if (output == "data.frame") as.data.frame(res) else tibble::as_tibble(res)
}
