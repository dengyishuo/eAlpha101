#' Add Alpha #001 Factor
#'
#' Formula:
#'   (rank(Ts_ArgMax(SignedPower(((returns < 0) ? stddev(returns, 20) : close), 2), 5)) - 0.5)
#'
#' @param data A data frame containing the required columns.
#' @param close_col Name of the close price column (default "close").
#' @param returns_col Name of the daily returns column (default "returns").
#' @param append If TRUE, append the alpha column to the input data.
#'              If FALSE, return only code, date, and alpha.
#' @param output Output type: "tibble" or "data.frame".
#' @return A data frame or tibble with an additional column `alpha001`.
#' @export
#'
#' @examples
#' \dontrun{
#' library(dplyr)
#' df <- data.frame(
#'   code = rep(c("A", "B"), each = 100),
#'   date = rep(seq.Date(Sys.Date() - 99, Sys.Date(), by = "day"), 2),
#'   close = rnorm(200, 100, 10),
#'   returns = rnorm(200, 0, 0.02)
#' )
#' df <- add_alpha001(df, append = TRUE)
#' head(df)
#' }
add_alpha001 <- function(data,
                         close_col = "close",
                         returns_col = "returns",
                         append = TRUE,
                         output = c("tibble", "data.frame")) {
  output <- match.arg(output)

  res <- data %>%
    dplyr::arrange(code, date) %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(
      cond = ifelse(.data[[returns_col]] < 0,
        ts_stddev(.data[[returns_col]], 20),
        .data[[close_col]]
      ),
      cond2 = signedpower(cond, 2),
      argmax_pos = ts_argmax(cond2, 5)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(alpha001 = cs_rank(argmax_pos) - 0.5) %>%
    dplyr::ungroup() %>%
    dplyr::select(-cond, -cond2, -argmax_pos)

  if (!append) res <- res %>% dplyr::select(code, date, alpha001)
  if (output == "data.frame") as.data.frame(res) else tibble::as_tibble(res)
}
