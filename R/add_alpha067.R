#' Add Alpha #067 Factor
#'
#' Cross-sectional rank of high minus its 2-day minimum, raised to the power of
#' the rank of correlation between industry-neutralized VWAP and industry-neutralized
#' adv20, multiplied by -1:
#' \code{rank(high - ts_min(high, 2))^rank(corr(IndNeutralize(vwap, sector),
#'   IndNeutralize(adv20, subindustry), 6)) * -1}.
#' If \code{industry_col} is \code{NULL}, neutralization is skipped.
#'
#' @param mkt_data A long-format panel data frame or tibble with columns
#'   \code{date}, \code{code}, \code{name}, and required price/volume columns.
#' @param high_col Character. Name of the high price column. Default is \code{"high"}.
#' @param vwap_col Character. Name of the VWAP column. Default is \code{"vwap"}.
#' @param volume_col Character. Name of the volume column. Default is \code{"volume"}.
#' @param industry_col Character or \code{NULL}. Name of the sector/industry column
#'   used for within-group demeaning of VWAP and adv20. If \code{NULL} (default),
#'   no neutralization is applied.
#' @param append Logical. If \code{TRUE} (default), appends \code{alpha067} to
#'   \code{mkt_data}. If \code{FALSE}, returns only \code{date}, \code{code},
#'   \code{name}, and \code{alpha067}.
#' @param output Character. Output format: \code{"tibble"} (default) or
#'   \code{"data.frame"}.
#'
#' @return A data frame or tibble with an additional numeric column \code{alpha067}.
#' @export
#' @importFrom dplyr arrange group_by ungroup mutate select
#' @importFrom tibble as_tibble
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha067(alpha_sim_data)
add_alpha067 <- function(mkt_data,
                         high_col     = "high",
                         vwap_col     = "vwap",
                         volume_col   = "volume",
                         industry_col = NULL,
                         append       = TRUE,
                         output       = c("tibble", "data.frame")) {
  output <- match.arg(output)

  res <- mkt_data %>%
    dplyr::arrange(code, date) %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(.adv20_67 = ts_sum(.data[[volume_col]], 20) / 20) %>%
    dplyr::ungroup()

  if (!is.null(industry_col)) {
    res <- res %>%
      dplyr::group_by(date, .data[[industry_col]]) %>%
      dplyr::mutate(
        .vwap_n67 = .data[[vwap_col]] - mean(.data[[vwap_col]], na.rm = TRUE),
        .adv_n67  = .adv20_67 - mean(.adv20_67, na.rm = TRUE)
      ) %>%
      dplyr::ungroup()
  } else {
    res <- res %>%
      dplyr::mutate(.vwap_n67 = .data[[vwap_col]], .adv_n67 = .adv20_67)
  }

  res <- res %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(
      .mn_h2   = ts_min(.data[[high_col]], 2),
      .corr67  = correlation(.vwap_n67, .adv_n67, 6)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(
      alpha067 = cs_rank(.data[[high_col]] - .mn_h2)^cs_rank(.corr67) * -1
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(-.adv20_67, -.vwap_n67, -.adv_n67, -.mn_h2, -.corr67)

  if (!append) res <- res %>% dplyr::select(date, code, name, alpha067)
  if (output == "data.frame") as.data.frame(res) else tibble::as_tibble(res)
}
