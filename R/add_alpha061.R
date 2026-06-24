#' Add Alpha #061 Factor
#'
#' Computes the WorldQuant Alpha 061 factor comparing vwap distance from its
#' minimum against its rolling correlation with average daily volume.
#'
#' @param mkt_data A long-format panel data frame or tibble with columns
#'   \code{date}, \code{code}, \code{name}, and required price/volume columns.
#' @param vwap_col Name of the vwap column (default \code{"vwap"}).
#' @param volume_col Name of the volume column (default \code{"volume"}).
#' @param append If \code{TRUE}, append the \code{alpha061} column to the input
#'   data frame. If \code{FALSE}, return only \code{date}, \code{code},
#'   \code{name}, and \code{alpha061}.
#' @param output Output format: \code{"tibble"} or \code{"data.frame"}.
#'
#' @return A data frame or tibble. When \code{append = TRUE}, the full input
#'   with an appended \code{alpha061} column is returned. When
#'   \code{append = FALSE}, only \code{date}, \code{code}, \code{name}, and
#'   \code{alpha061} are returned. The \code{alpha061} column is an integer
#'   (0 or 1).
#'
#' @details
#' Formula:
#' \code{rank(vwap - ts_min(vwap, 16)) < rank(correlation(vwap, adv180, 18))}
#' Returns 0/1 integer.
#'
#' @export
#' @importFrom dplyr arrange group_by ungroup mutate select
#' @importFrom tibble as_tibble
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha061(alpha_sim_data)
add_alpha061 <- function(mkt_data,
                         vwap_col   = "vwap",
                         volume_col = "volume",
                         append     = TRUE,
                         output     = c("tibble", "data.frame")) {
  output <- match.arg(output)

  res <- mkt_data %>%
    dplyr::arrange(code, date) %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(
      .mn_vw16 = ts_min(.data[[vwap_col]], 16),
      .adv180  = ts_sum(.data[[volume_col]], 180) / 180,
      .corr61  = correlation(.data[[vwap_col]], .adv180, 18)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(
      alpha061 = as.integer(
        cs_rank(.data[[vwap_col]] - .mn_vw16) < cs_rank(.corr61)
      )
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(-.mn_vw16, -.adv180, -.corr61)

  if (!append) res <- res %>% dplyr::select(date, code, name, alpha061)

  if (output == "data.frame") as.data.frame(res) else tibble::as_tibble(res)
}
