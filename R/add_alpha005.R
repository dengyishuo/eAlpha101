#' Add Alpha #005 Factor
#'
#' Formula:
#'   rank((open - (sum(vwap, 10) / 10))) * (-1 * abs(rank((close - vwap))))
#'
#' @param data A data frame with columns: code, date, open, vwap, close.
#' @param open_col Name of open price column (default "open").
#' @param vwap_col Name of VWAP column (default "vwap").
#' @param close_col Name of close price column (default "close").
#' @param append If TRUE, append alpha column; if FALSE, return code, date, alpha.
#' @param output Output type: "tibble" or "data.frame".
#' @return A data frame or tibble with an additional column `alpha005`.
#' @export
#'
#' @examples
#' \dontrun{
#' df <- data.frame(
#'   code = rep(c("A", "B"), each = 100),
#'   date = rep(seq.Date(Sys.Date() - 99, Sys.Date(), by = "day"), 2),
#'   open = rnorm(200, 100, 10),
#'   vwap = rnorm(200, 100, 10),
#'   close = rnorm(200, 100, 10)
#' )
#' df <- add_alpha005(df, append = TRUE)
#' head(df)
#' }
add_alpha005 <- function(data,
                         open_col = "open",
                         vwap_col = "vwap",
                         close_col = "close",
                         append = TRUE,
                         output = c("tibble", "data.frame")) {
  output <- match.arg(output)

  res <- data %>%
    dplyr::arrange(code, date) %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(sum_vwap10 = ts_sum(.data[[vwap_col]], 10)) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(
      term1 = cs_rank(.data[[open_col]] - (sum_vwap10 / 10)),
      term2_abs = abs(cs_rank(.data[[close_col]] - .data[[vwap_col]]))
    ) %>%
    dplyr::ungroup() %>%
    dplyr::mutate(alpha005 = term1 * (-1 * term2_abs)) %>%
    dplyr::select(-sum_vwap10, -term1, -term2_abs)

  if (!append) res <- res %>% dplyr::select(code, date, alpha005)
  if (output == "data.frame") as.data.frame(res) else tibble::as_tibble(res)
}
