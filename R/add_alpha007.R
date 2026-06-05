#' Add Alpha #007 Factor
#'
#' Formula:
#'   ((adv20 < volume) ? ((-1 * ts_rank(abs(delta(close, 7)), 60)) * sign(delta(close, 7))) : (-1 * 1))
#'
#' @param data A data frame with columns: code, date, adv20, volume, close.
#' @param adv20_col Name of adv20 column (default "adv20").
#' @param volume_col Name of volume column (default "volume").
#' @param close_col Name of close price column (default "close").
#' @param append If TRUE, append alpha column; if FALSE, return code, date, alpha.
#' @param output Output type: "tibble" or "data.frame".
#' @return A data frame or tibble with an additional column `alpha007`.
#' @export
#'
#' @examples
#' \dontrun{
#' df <- data.frame(
#'   code = rep(c("A", "B"), each = 100),
#'   date = rep(seq.Date(Sys.Date() - 99, Sys.Date(), by = "day"), 2),
#'   adv20 = rnorm(200, 1e6, 2e5),
#'   volume = rnorm(200, 1e6, 2e5),
#'   close = rnorm(200, 100, 10)
#' )
#' df <- add_alpha007(df, append = TRUE)
#' head(df)
#' }
add_alpha007 <- function(data,
                         adv20_col = "adv20",
                         volume_col = "volume",
                         close_col = "close",
                         append = TRUE,
                         output = c("tibble", "data.frame")) {
  output <- match.arg(output)

  res <- data %>%
    dplyr::arrange(code, date) %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(
      delta7 = delta(.data[[close_col]], 7),
      abs_delta7 = abs(delta7),
      sign_delta7 = sign(delta7),
      tsr_abs = ts_rank(abs_delta7, 60),
      alpha007 = dplyr::if_else(.data[[adv20_col]] < .data[[volume_col]],
        (-1 * tsr_abs) * sign_delta7,
        -1
      )
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(-delta7, -abs_delta7, -sign_delta7, -tsr_abs)

  if (!append) res <- res %>% dplyr::select(code, date, alpha007)
  if (output == "data.frame") as.data.frame(res) else tibble::as_tibble(res)
}
