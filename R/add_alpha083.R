#' Add Alpha #083 Factor
#'
#' @title Add Alpha #083 Factor
#'
#' @description
#' Alpha 083 captures the interaction between a delayed high-low-to-close ratio
#' and doubly ranked volume, normalized by the ratio of the price range to the
#' vwap-close spread, rewarding stocks where past range patterns align with
#' volume rank.
#'
#' @param mkt_data A data frame containing the required columns.
#' @param high_col Name of the high price column (default "high").
#' @param close_col Name of the close price column (default "close").
#' @param low_col Name of the low price column (default "low").
#' @param vwap_col Name of the vwap column (default "vwap").
#' @param volume_col Name of the volume column (default "volume").
#' @param append If TRUE, append the alpha column to the input data.
#'   If FALSE, return only date, code, name, and alpha083.
#' @param output Output type: "tibble" or "data.frame".
#'
#' @return A data frame or tibble with column \code{alpha083}.
#'
#' @export
#'
#' @importFrom dplyr arrange group_by mutate ungroup select if_else
#' @importFrom tibble as_tibble
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha083(alpha_sim_data)
add_alpha083 <- function(mkt_data,
                         high_col   = "high",
                         close_col  = "close",
                         low_col    = "low",
                         vwap_col   = "vwap",
                         volume_col = "volume",
                         append     = TRUE,
                         output     = c("tibble", "data.frame")) {
  output <- match.arg(output)

  res <- mkt_data %>%
    dplyr::arrange(code, date) %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(
      .sc5_83  = ts_sum(.data[[close_col]], 5) / 5,
      .hlr83   = (.data[[high_col]] - .data[[low_col]]) /
                 dplyr::if_else(abs(.sc5_83) < 1e-8, 1e-8, .sc5_83),
      .d2_hlr  = delay(.hlr83, 2),
      .vc83    = dplyr::if_else(
        abs(.data[[vwap_col]] - .data[[close_col]]) < 1e-8, 1e-8,
        .data[[vwap_col]] - .data[[close_col]]
      ),
      .denom83 = .hlr83 / .vc83
    ) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(
      .rk83a   = cs_rank(.d2_hlr),
      .rk_v83  = cs_rank(.data[[volume_col]]),
      .rk83b   = cs_rank(.rk_v83),
      alpha083 = (.rk83a * .rk83b) / .denom83
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(-.sc5_83, -.hlr83, -.d2_hlr, -.vc83, -.denom83, -.rk83a, -.rk_v83, -.rk83b)

  if (!append) {
    res <- res %>% dplyr::select(date, code, name, alpha083)
  }

  if (output == "tibble") {
    res <- tibble::as_tibble(res)
  } else {
    res <- as.data.frame(res)
  }

  res
}
