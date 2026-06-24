#' Add Alpha #082 Factor
#'
#' Two-term signal combining a time-series rank of decayed open delta with a
#' time-series rank of decayed correlation between pre-neutralized volume and open:
#' \code{-1 * ts_rank(decay_linear(delta(open, 1), 15), 5) +
#'   ts_rank(decay_linear(corr(neut_volume, open, 17), 7), 13)}.
#' The neutralized volume column (IndNeutralize by sector) must be pre-computed
#' and supplied via \code{neut_vol_col}.
#'
#' @param mkt_data A long-format panel data frame or tibble with columns
#'   \code{date}, \code{code}, \code{name}, and required price/volume columns.
#' @param open_col Character. Name of the open price column. Default is \code{"open"}.
#' @param neut_vol_col Character. Name of the pre-neutralized volume column
#'   (i.e., \code{IndNeutralize(volume, sector)} computed externally). Default is
#'   \code{"neut_volume"}.
#' @param append Logical. If \code{TRUE} (default), appends \code{alpha082} to
#'   \code{mkt_data}. If \code{FALSE}, returns only \code{date}, \code{code},
#'   \code{name}, and \code{alpha082}.
#' @param output Character. Output format: \code{"tibble"} (default) or
#'   \code{"data.frame"}.
#'
#' @return A data frame or tibble with an additional numeric column \code{alpha082}.
#' @export
#' @importFrom dplyr arrange group_by ungroup mutate select
#' @importFrom tibble as_tibble
#'
#' @examples
#' \dontrun{  # requires pre-neutralized columns not in alpha_sim_data
#' data(alpha_sim_data)
#' # Pre-neutralize required columns with eFactorCraft::add_industry_neutralize()
#' # before calling add_alpha082()
#' result <- add_alpha082(alpha_sim_data)
#' }
add_alpha082 <- function(mkt_data,
                         open_col     = "open",
                         neut_vol_col = "neut_volume",
                         append       = TRUE,
                         output       = c("tibble", "data.frame")) {
  output <- match.arg(output)

  res <- mkt_data %>%
    dplyr::arrange(code, date) %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(
      .d82     = delta(.data[[open_col]], 1),
      .dl82a   = decay_linear(.d82, 15),
      .tsr82a  = ts_rank(.dl82a, 5),
      .corr82  = correlation(.data[[neut_vol_col]], .data[[open_col]], 17),
      .dl82b   = decay_linear(.corr82, 7),
      .tsr82b  = ts_rank(.dl82b, 13),
      alpha082 = -1 * .tsr82a + .tsr82b
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(-.d82, -.dl82a, -.tsr82a, -.corr82, -.dl82b, -.tsr82b)

  if (!append) res <- res %>% dplyr::select(date, code, name, alpha082)
  if (output == "data.frame") as.data.frame(res) else tibble::as_tibble(res)
}
