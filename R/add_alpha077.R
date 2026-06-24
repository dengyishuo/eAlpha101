#' Add Alpha #077 Factor
#'
#' Computes the WorldQuant Alpha 077 factor as the element-wise minimum of two
#' cross-sectional ranks derived from decay-linear midpoint-vwap spread and
#' decay-linear midpoint-volume correlation.
#'
#' @param mkt_data A long-format panel data frame or tibble with columns
#'   \code{date}, \code{code}, \code{name}, and required price/volume columns.
#' @param high_col Name of the high price column (default \code{"high"}).
#' @param low_col Name of the low price column (default \code{"low"}).
#' @param vwap_col Name of the vwap column (default \code{"vwap"}).
#' @param volume_col Name of the volume column (default \code{"volume"}).
#' @param append If \code{TRUE}, append the \code{alpha077} column to the input
#'   data frame. If \code{FALSE}, return only \code{date}, \code{code},
#'   \code{name}, and \code{alpha077}.
#' @param output Output format: \code{"tibble"} or \code{"data.frame"}.
#'
#' @return A data frame or tibble. When \code{append = TRUE}, the full input
#'   with an appended \code{alpha077} column is returned. When
#'   \code{append = FALSE}, only \code{date}, \code{code}, \code{name}, and
#'   \code{alpha077} are returned.
#'
#' @details
#' Formula:
#' \code{min(rank(decay_linear((high+low)/2 - vwap, 20)),
#'   rank(decay_linear(corr((high+low)/2, adv40, 3), 6)))}
#'
#' @export
#' @importFrom dplyr arrange group_by ungroup mutate select
#' @importFrom tibble as_tibble
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha077(alpha_sim_data)
add_alpha077 <- function(mkt_data,
                         high_col   = "high",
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
      .hl2_77 = (.data[[high_col]] + .data[[low_col]]) / 2,
      .in77a  = .hl2_77 - .data[[vwap_col]],
      .dl77a  = decay_linear(.in77a, 20),
      .adv40  = ts_sum(.data[[volume_col]], 40) / 40,
      .corr77 = correlation(.hl2_77, .adv40, 3),
      .dl77b  = decay_linear(.corr77, 6)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(
      alpha077 = pmin(cs_rank(.dl77a), cs_rank(.dl77b), na.rm = TRUE)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(-.hl2_77, -.in77a, -.dl77a, -.adv40, -.corr77, -.dl77b)

  if (!append) res <- res %>% dplyr::select(date, code, name, alpha077)

  if (output == "data.frame") as.data.frame(res) else tibble::as_tibble(res)
}
