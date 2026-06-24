#' Add Alpha #073 Factor
#'
#' Computes the WorldQuant Alpha 073 factor as the negated maximum of a
#' cross-sectional rank of decay-linear vwap delta and a time-series rank of
#' decay-linear blended open-low relative change.
#'
#' @param mkt_data A long-format panel data frame or tibble with columns
#'   \code{date}, \code{code}, \code{name}, and required price/volume columns.
#' @param open_col Name of the open price column (default \code{"open"}).
#' @param low_col Name of the low price column (default \code{"low"}).
#' @param vwap_col Name of the vwap column (default \code{"vwap"}).
#' @param append If \code{TRUE}, append the \code{alpha073} column to the input
#'   data frame. If \code{FALSE}, return only \code{date}, \code{code},
#'   \code{name}, and \code{alpha073}.
#' @param output Output format: \code{"tibble"} or \code{"data.frame"}.
#'
#' @return A data frame or tibble. When \code{append = TRUE}, the full input
#'   with an appended \code{alpha073} column is returned. When
#'   \code{append = FALSE}, only \code{date}, \code{code}, \code{name}, and
#'   \code{alpha073} are returned.
#'
#' @details
#' Formula:
#' \code{max(rank(decay_linear(delta(vwap, 5), 3)),
#'   ts_rank(decay_linear((delta(open*0.147155 + low*(1-0.147155), 2) /
#'     (open*0.147155 + low*(1-0.147155))) * -1, 3), 17)) * -1}
#'
#' @export
#' @importFrom dplyr arrange group_by ungroup mutate select if_else
#' @importFrom tibble as_tibble
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha073(alpha_sim_data)
add_alpha073 <- function(mkt_data,
                         open_col  = "open",
                         low_col   = "low",
                         vwap_col  = "vwap",
                         append    = TRUE,
                         output    = c("tibble", "data.frame")) {
  output <- match.arg(output)

  res <- mkt_data %>%
    dplyr::arrange(code, date) %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(
      .dvwap5  = delta(.data[[vwap_col]], 5),
      .dl73a   = decay_linear(.dvwap5, 3),
      .mix73   = .data[[open_col]] * 0.147155 + .data[[low_col]] * (1 - 0.147155),
      .d2_mix  = delta(.mix73, 2),
      .ratio73 = (.d2_mix / dplyr::if_else(abs(.mix73) < 1e-8, 1e-8, .mix73)) * -1,
      .dl73b   = decay_linear(.ratio73, 3),
      .tsr73b  = ts_rank(.dl73b, 17)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(
      .rk73a   = cs_rank(.dl73a),
      alpha073 = pmax(.rk73a, .tsr73b, na.rm = TRUE) * -1
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(-.dvwap5, -.dl73a, -.mix73, -.d2_mix, -.ratio73,
                  -.dl73b, -.tsr73b, -.rk73a)

  if (!append) res <- res %>% dplyr::select(date, code, name, alpha073)

  if (output == "data.frame") as.data.frame(res) else tibble::as_tibble(res)
}
