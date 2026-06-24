#' Add Alpha #071 Factor
#'
#' Computes the WorldQuant Alpha 071 factor as the element-wise maximum of two
#' time-series rank signals derived from close-adv180 correlation and a
#' low-open-vwap squared deviation.
#'
#' @param mkt_data A long-format panel data frame or tibble with columns
#'   \code{date}, \code{code}, \code{name}, and required price/volume columns.
#' @param open_col Name of the open price column (default \code{"open"}).
#' @param close_col Name of the close price column (default \code{"close"}).
#' @param low_col Name of the low price column (default \code{"low"}).
#' @param vwap_col Name of the vwap column (default \code{"vwap"}).
#' @param volume_col Name of the volume column (default \code{"volume"}).
#' @param append If \code{TRUE}, append the \code{alpha071} column to the input
#'   data frame. If \code{FALSE}, return only \code{date}, \code{code},
#'   \code{name}, and \code{alpha071}.
#' @param output Output format: \code{"tibble"} or \code{"data.frame"}.
#'
#' @return A data frame or tibble. When \code{append = TRUE}, the full input
#'   with an appended \code{alpha071} column is returned. When
#'   \code{append = FALSE}, only \code{date}, \code{code}, \code{name}, and
#'   \code{alpha071} are returned.
#'
#' @details
#' Formula:
#' \code{max(ts_rank(decay_linear(corr(ts_rank(close, 3),
#'   ts_rank(adv180, 12), 18), 4), 16),
#'   ts_rank(decay_linear(rank((low + open - 2*vwap)^2), 16), 4))}
#'
#' @export
#' @importFrom dplyr arrange group_by ungroup mutate select
#' @importFrom tibble as_tibble
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha071(alpha_sim_data)
add_alpha071 <- function(mkt_data,
                         open_col   = "open",
                         close_col  = "close",
                         low_col    = "low",
                         vwap_col   = "vwap",
                         volume_col = "volume",
                         append     = TRUE,
                         output     = c("tibble", "data.frame")) {
  output <- match.arg(output)

  res <- mkt_data %>%
    dplyr::arrange(code, date) %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(
      .adv180    = ts_sum(.data[[volume_col]], 180) / 180,
      .tsr_c3    = ts_rank(.data[[close_col]], 3),
      .tsr_adv12 = ts_rank(.adv180, 12),
      .corr71    = correlation(.tsr_c3, .tsr_adv12, 18),
      .dl71a     = decay_linear(.corr71, 4),
      .tsr71a    = ts_rank(.dl71a, 16),
      .in71b     = (.data[[low_col]] + .data[[open_col]] - 2 * .data[[vwap_col]])^2
    ) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(.rk71b = cs_rank(.in71b)) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(
      .dl71b   = decay_linear(.rk71b, 16),
      .tsr71b  = ts_rank(.dl71b, 4),
      alpha071 = pmax(.tsr71a, .tsr71b, na.rm = TRUE)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(-.adv180, -.tsr_c3, -.tsr_adv12, -.corr71, -.dl71a,
                  -.tsr71a, -.in71b, -.rk71b, -.dl71b, -.tsr71b)

  if (!append) res <- res %>% dplyr::select(date, code, name, alpha071)

  if (output == "data.frame") as.data.frame(res) else tibble::as_tibble(res)
}
