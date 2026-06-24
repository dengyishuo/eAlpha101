#' @title Add Alpha 031 Factor
#'
#' @description Computes Alpha 031 as the sum of three components: the triple
#'   cross-sectional rank of the 10-day linearly decayed negative double-rank
#'   of 10-day close change, the cross-sectional rank of negative 3-day close
#'   change, and the sign of the cross-sectionally scaled 12-day correlation
#'   between 20-day average volume and low price.
#'
#' @param mkt_data A data frame or tibble containing panel market data with
#'   columns: date, code, name, open, high, low, close, volume, vwap, returns.
#' @param close_col Character. Name of the close price column. Default is "close".
#' @param low_col Character. Name of the low price column. Default is "low".
#' @param volume_col Character. Name of the volume column. Default is "volume".
#' @param append Logical. If TRUE (default), appends the alpha column to
#'   mkt_data. If FALSE, returns only date, code, name, and alpha031.
#' @param output Character. One of "tibble" (default) or "data.frame".
#'
#' @return A tibble or data frame with an added column alpha031. When
#'   append = FALSE, only date, code, name, and alpha031 are returned.
#'
#' @export
#'
#' @importFrom dplyr arrange group_by mutate ungroup select
#' @importFrom tibble as_tibble
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha031(alpha_sim_data)
add_alpha031 <- function(mkt_data,
                          close_col  = "close",
                          low_col    = "low",
                          volume_col = "volume",
                          append     = TRUE,
                          output     = c("tibble", "data.frame")) {
  output <- match.arg(output)

  res <- mkt_data %>%
    dplyr::arrange(code, date) %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(.dc10 = delta(.data[[close_col]], 10)) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(
      .rk31a = cs_rank(.dc10),
      .rk31b = cs_rank(.rk31a)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(
      .dl31  = decay_linear(-1 * .rk31b, 10),
      .dc3   = delta(.data[[close_col]], 3),
      .adv20 = ts_sum(.data[[volume_col]], 20) / 20,
      .cr31  = correlation(.adv20, .data[[low_col]], 12)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(
      .rk31c   = cs_rank(.dl31),
      .rk31d   = cs_rank(.rk31c),
      .rk31e   = cs_rank(.rk31d),
      .rk31f   = cs_rank(-1 * .dc3),
      .sc31    = scale_alpha(.cr31),
      alpha031 = .rk31e + .rk31f + sign(.sc31)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(-.dc10, -.rk31a, -.rk31b, -.dl31, -.dc3, -.adv20, -.cr31,
                  -.rk31c, -.rk31d, -.rk31e, -.rk31f, -.sc31)

  if (!append) res <- res %>% dplyr::select(date, code, name, alpha031)
  if (output == "data.frame") as.data.frame(res) else tibble::as_tibble(res)
}
