#' Add Alpha #090 Factor
#'
#' Cross-sectional rank of a weighted close/VWAP mix multiplied by time-series
#' rank of correlation between pre-neutralized adv90 and close, times -1:
#' \code{rank(close*0.369701+vwap*(1-0.369701)) *
#'   ts_rank(corr(neut_adv90, close, 18), 13) * -1}.
#' The neutralized adv90 column (IndNeutralize by subindustry) must be pre-computed
#' and supplied via \code{neut_adv90_col}.
#'
#' @param mkt_data A long-format panel data frame or tibble with columns
#'   \code{date}, \code{code}, \code{name}, and required price/volume columns.
#' @param close_col Character. Name of the close price column. Default is \code{"close"}.
#' @param vwap_col Character. Name of the VWAP column. Default is \code{"vwap"}.
#' @param neut_adv90_col Character. Name of the pre-neutralized 90-day average volume
#'   column (i.e., \code{IndNeutralize(adv90, subindustry)} computed externally).
#'   Default is \code{"neut_adv90"}.
#' @param append Logical. If \code{TRUE} (default), appends \code{alpha090} to
#'   \code{mkt_data}. If \code{FALSE}, returns only \code{date}, \code{code},
#'   \code{name}, and \code{alpha090}.
#' @param output Character. Output format: \code{"tibble"} (default) or
#'   \code{"data.frame"}.
#'
#' @return A data frame or tibble with an additional numeric column \code{alpha090}.
#' @export
#' @importFrom dplyr arrange group_by ungroup mutate select
#' @importFrom tibble as_tibble
#'
#' @examples
#' \dontrun{  # requires pre-neutralized columns not in alpha_sim_data
#' data(alpha_sim_data)
#' # Pre-neutralize required columns with eFactorCraft::add_industry_neutralize()
#' # before calling add_alpha090()
#' result <- add_alpha090(alpha_sim_data)
#' }
add_alpha090 <- function(mkt_data,
                         close_col      = "close",
                         vwap_col       = "vwap",
                         neut_adv90_col = "neut_adv90",
                         append         = TRUE,
                         output         = c("tibble", "data.frame")) {
  output <- match.arg(output)

  res <- mkt_data %>%
    dplyr::arrange(code, date) %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(
      .mix90  = .data[[close_col]] * 0.369701 + .data[[vwap_col]] * (1 - 0.369701),
      .corr90 = correlation(.data[[neut_adv90_col]], .data[[close_col]], 18),
      .tsr90  = ts_rank(.corr90, 13)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(
      alpha090 = cs_rank(.mix90) * .tsr90 * -1
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(-.mix90, -.corr90, -.tsr90)

  if (!append) res <- res %>% dplyr::select(date, code, name, alpha090)
  if (output == "data.frame") as.data.frame(res) else tibble::as_tibble(res)
}
