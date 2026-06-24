#' Add Alpha016 Factor
#'
#' @title Add Alpha016 Factor
#'
#' @description
#' Computes WorldQuant Alpha101 Alpha016:
#' \code{-1 * rank(covariance(rank(high), rank(volume), 5))}.
#' Takes the cross-sectional rank of the rolling 5-day covariance between
#' ranked high prices and ranked volumes, then negates.
#'
#' @param mkt_data A long-format panel data frame or tibble with columns
#'   \code{date}, \code{code}, \code{name}, and required price/volume columns.
#' @param high_col Name of the high price column (default \code{"high"}).
#' @param volume_col Name of the volume column (default \code{"volume"}).
#' @param append Logical. If \code{TRUE}, append the alpha column to the input
#'   data. If \code{FALSE}, return only \code{date}, \code{code}, \code{name},
#'   and the alpha column.
#' @param output Output type: \code{"tibble"} or \code{"data.frame"}.
#'
#' @return A tibble or data frame with an additional column \code{alpha016}.
#'
#' @export
#'
#' @importFrom dplyr arrange group_by mutate ungroup select
#' @importFrom tibble as_tibble
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha016(alpha_sim_data)
add_alpha016 <- function(mkt_data,
                         high_col   = "high",
                         volume_col = "volume",
                         append     = TRUE,
                         output     = c("tibble", "data.frame")) {
  output <- match.arg(output)

  res <- mkt_data %>%
    dplyr::arrange(code, date) %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(
      .rk_h16 = cs_rank(.data[[high_col]]),
      .rk_v16 = cs_rank(.data[[volume_col]])
    ) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(.cov16 = covariance(.rk_h16, .rk_v16, 5)) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(alpha016 = -1 * cs_rank(.cov16)) %>%
    dplyr::ungroup() %>%
    dplyr::select(-.rk_h16, -.rk_v16, -.cov16)

  if (!append) res <- res %>% dplyr::select(date, code, name, alpha016)
  if (output == "data.frame") as.data.frame(res) else tibble::as_tibble(res)
}
