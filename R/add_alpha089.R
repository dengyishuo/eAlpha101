#' Add Alpha #089 Factor
#'
#' Difference between time-series rank of decayed correlation between low and
#' adv10, and time-series rank of decayed delta of pre-neutralized VWAP:
#' \code{ts_rank(decay_linear(corr(low, adv10, 7), 6), 4) -
#'   ts_rank(decay_linear(delta(neut_vwap, 3), 10), 15)}.
#' The neutralized VWAP column (IndNeutralize by industry) must be pre-computed
#' and supplied via \code{neut_vwap_col}.
#'
#' @param mkt_data A long-format panel data frame or tibble with columns
#'   \code{date}, \code{code}, \code{name}, and required price/volume columns.
#' @param low_col Character. Name of the low price column. Default is \code{"low"}.
#' @param volume_col Character. Name of the volume column. Default is \code{"volume"}.
#' @param neut_vwap_col Character. Name of the pre-neutralized VWAP column
#'   (i.e., \code{IndNeutralize(vwap, industry)} computed externally).
#'   Default is \code{"neut_vwap"}.
#' @param append Logical. If \code{TRUE} (default), appends \code{alpha089} to
#'   \code{mkt_data}. If \code{FALSE}, returns only \code{date}, \code{code},
#'   \code{name}, and \code{alpha089}.
#' @param output Character. Output format: \code{"tibble"} (default) or
#'   \code{"data.frame"}.
#'
#' @return A data frame or tibble with an additional numeric column \code{alpha089}.
#' @export
#' @importFrom dplyr arrange group_by ungroup mutate select
#' @importFrom tibble as_tibble
#'
#' @examples
#' \dontrun{  # requires pre-neutralized columns not in alpha_sim_data
#' data(alpha_sim_data)
#' # Pre-neutralize required columns with eFactorCraft::add_industry_neutralize()
#' # before calling add_alpha089()
#' result <- add_alpha089(alpha_sim_data)
#' }
add_alpha089 <- function(mkt_data,
                         low_col       = "low",
                         volume_col    = "volume",
                         neut_vwap_col = "neut_vwap",
                         append        = TRUE,
                         output        = c("tibble", "data.frame")) {
  output <- match.arg(output)

  res <- mkt_data %>%
    dplyr::arrange(code, date) %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(
      .adv10_89 = ts_sum(.data[[volume_col]], 10) / 10,
      .corr89   = correlation(.data[[low_col]], .adv10_89, 7),
      .dl89a    = decay_linear(.corr89, 6),
      .tsr89a   = ts_rank(.dl89a, 4),
      .d89      = delta(.data[[neut_vwap_col]], 3),
      .dl89b    = decay_linear(.d89, 10),
      .tsr89b   = ts_rank(.dl89b, 15),
      alpha089  = .tsr89a - .tsr89b
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(-.adv10_89, -.corr89, -.dl89a, -.tsr89a, -.d89, -.dl89b, -.tsr89b)

  if (!append) res <- res %>% dplyr::select(date, code, name, alpha089)
  if (output == "data.frame") as.data.frame(res) else tibble::as_tibble(res)
}
