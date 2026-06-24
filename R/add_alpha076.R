#' Add Alpha #076 Factor
#'
#' Takes the maximum of the time-series rank of a decayed correlation between
#' VWAP and a weighted high/VWAP mix, and the 5-day time-series rank of a decayed
#' correlation between industry-neutralized close and adv20:
#' \code{max(rank(decay_linear(delta(vwap, 1.24383), 11.8259)),
#'   ts_rank(decay_linear(ts_rank(corr(IndNeutralize(low, IndClass.sector),
#'   adv81, 8.14941), 19.569), 17.1543), 19.383)) * -1}.
#' Simplified implementation: if \code{industry_col} is \code{NULL}, neutralization
#' is skipped.
#'
#' @param mkt_data A long-format panel data frame or tibble with columns
#'   \code{date}, \code{code}, \code{name}, and required price/volume columns.
#' @param low_col Character. Name of the low price column. Default is \code{"low"}.
#' @param vwap_col Character. Name of the VWAP column. Default is \code{"vwap"}.
#' @param volume_col Character. Name of the volume column. Default is \code{"volume"}.
#' @param industry_col Character or \code{NULL}. Name of the sector/industry column
#'   used for within-group demeaning of low. If \code{NULL} (default), no
#'   neutralization is applied.
#' @param append Logical. If \code{TRUE} (default), appends \code{alpha076} to
#'   \code{mkt_data}. If \code{FALSE}, returns only \code{date}, \code{code},
#'   \code{name}, and \code{alpha076}.
#' @param output Character. Output format: \code{"tibble"} (default) or
#'   \code{"data.frame"}.
#'
#' @return A data frame or tibble with an additional numeric column \code{alpha076}.
#' @export
#' @importFrom dplyr arrange group_by ungroup mutate select
#' @importFrom tibble as_tibble
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha076(alpha_sim_data)
add_alpha076 <- function(mkt_data,
                         low_col      = "low",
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
      dplyr::mutate(.low_n76 = .data[[low_col]] - mean(.data[[low_col]], na.rm = TRUE)) %>%
      dplyr::ungroup()
  } else {
    res <- res %>% dplyr::mutate(.low_n76 = .data[[low_col]])
  }

  res <- res %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(
      .dv76    = delta(.data[[vwap_col]], 1),
      .dl76a   = decay_linear(.dv76, 12),
      .tsr76a  = ts_rank(.dl76a, 12),
      .adv81   = ts_sum(.data[[volume_col]], 81) / 81,
      .corr76  = correlation(.low_n76, .adv81, 8),
      .tsr76b  = ts_rank(.corr76, 20),
      .dl76b   = decay_linear(.tsr76b, 17),
      .tsr76c  = ts_rank(.dl76b, 19),
      alpha076 = pmax(.tsr76a, .tsr76c, na.rm = TRUE) * -1
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(-.low_n76, -.dv76, -.dl76a, -.tsr76a, -.adv81, -.corr76, -.tsr76b, -.dl76b, -.tsr76c)

  if (!append) res <- res %>% dplyr::select(date, code, name, alpha076)
  if (output == "data.frame") as.data.frame(res) else tibble::as_tibble(res)
}
