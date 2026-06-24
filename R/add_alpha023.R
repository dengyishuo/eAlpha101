#' Add Alpha023 Factor
#'
#' @title Add Alpha023 Factor
#'
#' @description
#' Computes WorldQuant Alpha101 Alpha023:
#' \code{(sma(high, 20) < high) ? -1 * delta(high, 2) : 0}.
#' When today's high exceeds its 20-day moving average, the factor equals the
#' negated 2-day change in high; otherwise it is zero.
#'
#' @param mkt_data A long-format panel data frame or tibble with columns
#'   \code{date}, \code{code}, \code{name}, and required price/volume columns.
#' @param high_col Name of the high price column (default \code{"high"}).
#' @param append Logical. If \code{TRUE}, append the alpha column to the input
#'   data. If \code{FALSE}, return only \code{date}, \code{code}, \code{name},
#'   and the alpha column.
#' @param output Output type: \code{"tibble"} or \code{"data.frame"}.
#'
#' @return A tibble or data frame with an additional column \code{alpha023}.
#'
#' @export
#'
#' @importFrom dplyr arrange group_by mutate ungroup select
#' @importFrom tibble as_tibble
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha023(alpha_sim_data)
add_alpha023 <- function(mkt_data,
                         high_col = "high",
                         append   = TRUE,
                         output   = c("tibble", "data.frame")) {
  output <- match.arg(output)

  res <- mkt_data %>%
    dplyr::arrange(code, date) %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(
      .sma_h20 = ts_sum(.data[[high_col]], 20) / 20,
      .d_h2    = delta(.data[[high_col]], 2),
      alpha023 = ifelse(.sma_h20 < .data[[high_col]], -1 * .d_h2, 0)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(-.sma_h20, -.d_h2)

  if (!append) res <- res %>% dplyr::select(date, code, name, alpha023)
  if (output == "data.frame") as.data.frame(res) else tibble::as_tibble(res)
}
