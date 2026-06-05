#' Add Alpha #006 Factor
#'
#' Formula:
#'   -1 * correlation(open, volume, 10)
#'
#' @param data A data frame with columns: code, date, open, volume.
#' @param open_col Name of open price column (default "open").
#' @param volume_col Name of volume column (default "volume").
#' @param append If TRUE, append alpha column; if FALSE, return code, date, alpha.
#' @param output Output type: "tibble" or "data.frame".
#' @return A data frame or tibble with an additional column `alpha006`.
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
#' df <- add_alpha006(df, append = TRUE)
#' head(df)
#' }
add_alpha006 <- function(data,
                         open_col = "open",
                         volume_col = "volume",
                         append = TRUE,
                         output = c("tibble", "data.frame")) {
  output <- match.arg(output)

  res <- data %>%
    dplyr::arrange(code, date) %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(alpha006 = -1 * correlation(.data[[open_col]], .data[[volume_col]], 10)) %>%
    dplyr::ungroup()

  if (!append) res <- res %>% dplyr::select(code, date, alpha006)
  if (output == "data.frame") as.data.frame(res) else tibble::as_tibble(res)
}
