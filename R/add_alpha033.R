#' @title Add Alpha 033 Factor
#'
#' @description Computes Alpha 033 as the cross-sectional rank of negative one
#'   plus the ratio of open to close price, reflecting the relative intraday
#'   return spread across stocks on each date and identifying stocks where the
#'   open is high relative to close compared to peers.
#'
#' @param mkt_data A data frame or tibble containing panel market data with
#'   columns: date, code, name, open, high, low, close, volume, vwap, returns.
#' @param open_col Character. Name of the open price column. Default is "open".
#' @param close_col Character. Name of the close price column. Default is "close".
#' @param append Logical. If TRUE (default), appends the alpha column to
#'   mkt_data. If FALSE, returns only date, code, name, and alpha033.
#' @param output Character. One of "tibble" (default) or "data.frame".
#'
#' @return A tibble or data frame with an added column alpha033. When
#'   append = FALSE, only date, code, name, and alpha033 are returned.
#'
#' @export
#'
#' @importFrom dplyr arrange group_by mutate ungroup select
#' @importFrom tibble as_tibble
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha033(alpha_sim_data)
add_alpha033 <- function(mkt_data,
                          open_col  = "open",
                          close_col = "close",
                          append    = TRUE,
                          output    = c("tibble", "data.frame")) {
  output <- match.arg(output)

  res <- mkt_data %>%
    dplyr::arrange(code, date) %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(
      alpha033 = cs_rank(-1 + .data[[open_col]] / .data[[close_col]])
    ) %>%
    dplyr::ungroup()

  if (!append) res <- res %>% dplyr::select(date, code, name, alpha033)
  if (output == "data.frame") as.data.frame(res) else tibble::as_tibble(res)
}
