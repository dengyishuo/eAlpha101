#' @title Add Alpha 038 Factor
#'
#' @description Computes Alpha 038 as the negative product of the
#'   cross-sectional rank of the 10-day time-series rank of open price
#'   and the cross-sectional rank of the close-to-open price ratio,
#'   penalizing stocks with both historically high open ranks and high
#'   close-to-open ratios.
#'
#' @param mkt_data A data frame or tibble containing panel market data with
#'   columns: date, code, name, open, high, low, close, volume, vwap, returns.
#' @param open_col Character. Name of the open price column. Default is "open".
#' @param close_col Character. Name of the close price column. Default is "close".
#' @param append Logical. If TRUE (default), appends the alpha column to
#'   mkt_data. If FALSE, returns only date, code, name, and alpha038.
#' @param output Character. One of "tibble" (default) or "data.frame".
#'
#' @return A tibble or data frame with an added column alpha038. When
#'   append = FALSE, only date, code, name, and alpha038 are returned.
#'
#' @export
#'
#' @importFrom dplyr arrange group_by mutate ungroup select if_else
#' @importFrom tibble as_tibble
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha038(alpha_sim_data)
add_alpha038 <- function(mkt_data,
                          open_col  = "open",
                          close_col = "close",
                          append    = TRUE,
                          output    = c("tibble", "data.frame")) {
  output <- match.arg(output)

  res <- mkt_data %>%
    dplyr::arrange(code, date) %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(
      .tsr_o10 = ts_rank(.data[[open_col]], 10),
      .co_rat  = dplyr::if_else(
        .data[[open_col]] == 0, 1,
        .data[[close_col]] / .data[[open_col]]
      )
    ) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(
      alpha038 = -1 * cs_rank(.tsr_o10) * cs_rank(.co_rat)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(-.tsr_o10, -.co_rat)

  if (!append) res <- res %>% dplyr::select(date, code, name, alpha038)
  if (output == "data.frame") as.data.frame(res) else tibble::as_tibble(res)
}
