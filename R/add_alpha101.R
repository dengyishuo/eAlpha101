#' Add Alpha #101 Factor
#'
#' @title Add Alpha #101 Factor
#'
#' @description
#' Alpha 101 measures the normalized intraday price change as the ratio of the
#' close-to-open move divided by the full daily trading range, capturing how
#' much of the day's range is attributable to net directional price drift.
#'
#' @param mkt_data A data frame containing the required columns.
#' @param open_col Name of the open price column (default "open").
#' @param high_col Name of the high price column (default "high").
#' @param close_col Name of the close price column (default "close").
#' @param low_col Name of the low price column (default "low").
#' @param append If TRUE, append the alpha column to the input data.
#'   If FALSE, return only date, code, name, and alpha101.
#' @param output Output type: "tibble" or "data.frame".
#'
#' @return A data frame or tibble with column \code{alpha101}.
#'
#' @export
#'
#' @importFrom dplyr arrange mutate select
#' @importFrom tibble as_tibble
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha101(alpha_sim_data)
add_alpha101 <- function(mkt_data,
                         open_col  = "open",
                         high_col  = "high",
                         close_col = "close",
                         low_col   = "low",
                         append    = TRUE,
                         output    = c("tibble", "data.frame")) {
  output <- match.arg(output)

  res <- mkt_data %>%
    dplyr::arrange(code, date) %>%
    dplyr::mutate(
      alpha101 = (.data[[close_col]] - .data[[open_col]]) /
                 (.data[[high_col]] - .data[[low_col]] + 0.001)
    )

  if (!append) {
    res <- res %>% dplyr::select(date, code, name, alpha101)
  }

  if (output == "tibble") {
    res <- tibble::as_tibble(res)
  } else {
    res <- as.data.frame(res)
  }

  res
}
