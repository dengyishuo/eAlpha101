#' Add Alpha #003 Factor
#'
#' Formula:
#'   -1 * correlation(rank(open), rank(volume), 10)
#'
#' @param data A data frame with columns: code, date, open, volume.
#' @param open_col Name of open price column (default "open").
#' @param volume_col Name of volume column (default "volume").
#' @param append If TRUE, append alpha column; if FALSE, return code, date, alpha.
#' @param output Output type: "tibble" or "data.frame".
#' @return A data frame or tibble with an additional column `alpha003`.
#' @export
#'
#' @examples
#' \dontrun{
#' df <- data.frame(
#'   code = rep(c("A", "B"), each = 100),
#'   date = rep(seq.Date(Sys.Date() - 99, Sys.Date(), by = "day"), 2),
#'   open = rnorm(200, 100, 10),
#'   volume = rnorm(200, 1e6, 2e5)
#' )
#' df <- add_alpha003(df, append = TRUE)
#' head(df)
#' }
add_alpha003 <- function(data,
                         open_col = "open",
                         volume_col = "volume",
                         append = TRUE,
                         output = c("tibble", "data.frame")) {
  output <- match.arg(output)

  res <- data %>%
    dplyr::arrange(code, date) %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(
      rank_open = cs_rank(.data[[open_col]]),
      rank_vol = cs_rank(.data[[volume_col]])
    ) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(alpha003 = -1 * correlation(rank_open, rank_vol, 10)) %>%
    dplyr::ungroup() %>%
    dplyr::select(-rank_open, -rank_vol)

  if (!append) res <- res %>% dplyr::select(code, date, alpha003)
  if (output == "data.frame") as.data.frame(res) else tibble::as_tibble(res)
}
