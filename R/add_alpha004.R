#' Add Alpha #004 Factor
#'
#' Formula:
#'   -1 * Ts_Rank(rank(low), 9)
#'
#' @param data A data frame with columns: code, date, low.
#' @param low_col Name of low price column (default "low").
#' @param append If TRUE, append alpha column; if FALSE, return code, date, alpha.
#' @param output Output type: "tibble" or "data.frame".
#' @return A data frame or tibble with an additional column `alpha004`.
#' @export
#'
#' @examples
#' \dontrun{
#' df <- data.frame(
#'   code = rep(c("A", "B"), each = 100),
#'   date = rep(seq.Date(Sys.Date() - 99, Sys.Date(), by = "day"), 2),
#'   low = rnorm(200, 95, 10)
#' )
#' df <- add_alpha004(df, append = TRUE)
#' head(df)
#' }
add_alpha004 <- function(data,
                         low_col = "low",
                         append = TRUE,
                         output = c("tibble", "data.frame")) {
  output <- match.arg(output)


  res <- data %>%
    dplyr::arrange(code, date) %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(rank_low = cs_rank(.data[[low_col]])) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(alpha004 = -1 * ts_rank(rank_low, 9)) %>%
    dplyr::ungroup() %>%
    dplyr::select(-rank_low)

  if (!append) res <- res %>% dplyr::select(code, date, alpha004)
  if (output == "data.frame") as.data.frame(res) else tibble::as_tibble(res)
}
