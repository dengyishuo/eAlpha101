#' Add Alpha #060 Factor
#'
#' Computes the WorldQuant Alpha 060 factor using price range and volume weighted
#' position to capture momentum and argmax signals cross-sectionally.
#'
#' @param mkt_data A long-format panel data frame or tibble with columns
#'   \code{date}, \code{code}, \code{name}, and required price/volume columns.
#' @param high_col Name of the high price column (default \code{"high"}).
#' @param close_col Name of the close price column (default \code{"close"}).
#' @param low_col Name of the low price column (default \code{"low"}).
#' @param volume_col Name of the volume column (default \code{"volume"}).
#' @param append If \code{TRUE}, append the \code{alpha060} column to the input
#'   data frame. If \code{FALSE}, return only \code{date}, \code{code},
#'   \code{name}, and \code{alpha060}.
#' @param output Output format: \code{"tibble"} or \code{"data.frame"}.
#'
#' @return A data frame or tibble. When \code{append = TRUE}, the full input
#'   with an appended \code{alpha060} column is returned. When
#'   \code{append = FALSE}, only \code{date}, \code{code}, \code{name}, and
#'   \code{alpha060} are returned.
#'
#' @details
#' Formula:
#' \code{-(2 * scale(rank(((close-low)-(high-close))/(high-low)*volume)) -
#'   scale(rank(ts_argmax(close, 10))))}
#'
#' @export
#' @importFrom dplyr arrange group_by ungroup mutate select if_else
#' @importFrom tibble as_tibble
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha060(alpha_sim_data)
add_alpha060 <- function(mkt_data,
                         high_col   = "high",
                         close_col  = "close",
                         low_col    = "low",
                         volume_col = "volume",
                         append     = TRUE,
                         output     = c("tibble", "data.frame")) {
  output <- match.arg(output)

  res <- mkt_data %>%
    dplyr::arrange(code, date) %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(
      .denom60 = dplyr::if_else(
        abs(.data[[high_col]] - .data[[low_col]]) < 1e-8,
        1e-8,
        .data[[high_col]] - .data[[low_col]]
      ),
      .inner60 = ((.data[[close_col]] - .data[[low_col]]) -
                  (.data[[high_col]] - .data[[close_col]])) /
                 .denom60 * .data[[volume_col]],
      .arg_c10 = ts_argmax(.data[[close_col]], 10)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(
      .rk60a   = cs_rank(.inner60),
      .rk60b   = cs_rank(.arg_c10),
      alpha060 = -(2 * scale_alpha(.rk60a) - scale_alpha(.rk60b))
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(-.denom60, -.inner60, -.arg_c10, -.rk60a, -.rk60b)

  if (!append) res <- res %>% dplyr::select(date, code, name, alpha060)

  if (output == "data.frame") as.data.frame(res) else tibble::as_tibble(res)
}
