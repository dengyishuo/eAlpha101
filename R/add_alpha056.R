#' Add Alpha #056 Factor
#'
#' Computes a binary reversal signal based on whether the cross-sectional rank
#' of the 10-day mean return is below the rank of the product of returns and
#' market capitalization: \code{-(rank(sma(returns, 10)) < rank(returns * cap))}.
#'
#' @param mkt_data A long-format panel data frame or tibble with columns
#'   \code{date}, \code{code}, \code{name}, required price/volume columns, and
#'   a market capitalization column (see \code{cap_col}).
#' @param returns_col Character. Name of the daily returns column. Default is \code{"returns"}.
#' @param cap_col Character. Name of the market capitalization column in \code{mkt_data}.
#'   Default is \code{"cap"}.
#' @param append Logical. If \code{TRUE} (default), appends the \code{alpha056}
#'   column to \code{mkt_data}. If \code{FALSE}, returns only \code{date},
#'   \code{code}, \code{name}, and \code{alpha056}.
#' @param output Character. Output format: \code{"tibble"} (default) or
#'   \code{"data.frame"}.
#'
#' @return A data frame or tibble with an additional integer column \code{alpha056}
#'   (0 or -1).
#' @export
#' @importFrom dplyr arrange group_by ungroup mutate select
#' @importFrom tibble as_tibble
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha056(alpha_sim_data)
add_alpha056 <- function(mkt_data,
                         returns_col = "returns",
                         cap_col     = "cap",
                         append      = TRUE,
                         output      = c("tibble", "data.frame")) {
  output <- match.arg(output)

  res <- mkt_data %>%
    dplyr::arrange(code, date) %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(
      .sma_ret10 = ts_sum(.data[[returns_col]], 10) / 10,
      .ret_cap56 = .data[[returns_col]] * .data[[cap_col]]
    ) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(
      alpha056 = as.integer(cs_rank(.sma_ret10) < cs_rank(.ret_cap56)) * -1L
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(-.sma_ret10, -.ret_cap56)

  if (!append) {
    res <- res %>% dplyr::select(date, code, name, alpha056)
  }

  if (output == "data.frame") as.data.frame(res) else tibble::as_tibble(res)
}
