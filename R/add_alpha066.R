#' Add Alpha #066 Factor
#'
#' Computes the WorldQuant Alpha 066 factor combining a cross-sectional rank of
#' decay-linear vwap delta with a time-series rank of decay-linear low-vwap
#' ratio, negated.
#'
#' @param mkt_data A long-format panel data frame or tibble with columns
#'   \code{date}, \code{code}, \code{name}, and required price/volume columns.
#' @param open_col Name of the open price column (default \code{"open"}).
#' @param high_col Name of the high price column (default \code{"high"}).
#' @param low_col Name of the low price column (default \code{"low"}).
#' @param vwap_col Name of the vwap column (default \code{"vwap"}).
#' @param append If \code{TRUE}, append the \code{alpha066} column to the input
#'   data frame. If \code{FALSE}, return only \code{date}, \code{code},
#'   \code{name}, and \code{alpha066}.
#' @param output Output format: \code{"tibble"} or \code{"data.frame"}.
#'
#' @return A data frame or tibble. When \code{append = TRUE}, the full input
#'   with an appended \code{alpha066} column is returned. When
#'   \code{append = FALSE}, only \code{date}, \code{code}, \code{name}, and
#'   \code{alpha066} are returned.
#'
#' @details
#' Formula:
#' \code{(rank(decay_linear(delta(vwap, 4), 7)) +
#'   ts_rank(decay_linear((low - vwap) / (open - (high+low)/2), 11), 7)) * -1}
#'
#' @export
#' @importFrom dplyr arrange group_by ungroup mutate select if_else
#' @importFrom tibble as_tibble
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha066(alpha_sim_data)
add_alpha066 <- function(mkt_data,
                         open_col  = "open",
                         high_col  = "high",
                         low_col   = "low",
                         vwap_col  = "vwap",
                         append    = TRUE,
                         output    = c("tibble", "data.frame")) {
  output <- match.arg(output)

  res <- mkt_data %>%
    dplyr::arrange(code, date) %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(
      .dvwap4  = delta(.data[[vwap_col]], 4),
      .dl66a   = decay_linear(.dvwap4, 7),
      .numer66 = .data[[low_col]] - .data[[vwap_col]],
      .mid66   = (.data[[high_col]] + .data[[low_col]]) / 2,
      .denom66 = dplyr::if_else(
        abs(.data[[open_col]] - .mid66) < 1e-8,
        1e-8,
        .data[[open_col]] - .mid66
      ),
      .ratio66 = .numer66 / .denom66,
      .dl66b   = decay_linear(.ratio66, 11),
      .tsr66b  = ts_rank(.dl66b, 7)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(
      alpha066 = (cs_rank(.dl66a) + .tsr66b) * -1
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(-.dvwap4, -.dl66a, -.numer66, -.mid66, -.denom66,
                  -.ratio66, -.dl66b, -.tsr66b)

  if (!append) res <- res %>% dplyr::select(date, code, name, alpha066)

  if (output == "data.frame") as.data.frame(res) else tibble::as_tibble(res)
}
