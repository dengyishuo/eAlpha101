#' Add Alpha #098 Factor
#'
#' @title Add Alpha #098 Factor
#'
#' @description
#' Alpha 098 subtracts the rank of a decay-weighted time-series rank of the
#' argmin of the open-to-adv15 correlation from the rank of a decay-weighted
#' vwap-to-smoothed-adv5 correlation, reflecting the divergence between
#' short-term price-flow alignment and longer-term order flow timing.
#'
#' @param mkt_data A data frame containing the required columns.
#' @param open_col Name of the open price column (default "open").
#' @param vwap_col Name of the vwap column (default "vwap").
#' @param volume_col Name of the volume column (default "volume").
#' @param append If TRUE, append the alpha column to the input data.
#'   If FALSE, return only date, code, name, and alpha098.
#' @param output Output type: "tibble" or "data.frame".
#'
#' @return A data frame or tibble with column \code{alpha098}.
#'
#' @export
#'
#' @importFrom dplyr arrange group_by mutate ungroup select
#' @importFrom tibble as_tibble
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha098(alpha_sim_data)
add_alpha098 <- function(mkt_data,
                         open_col   = "open",
                         vwap_col   = "vwap",
                         volume_col = "volume",
                         append     = TRUE,
                         output     = c("tibble", "data.frame")) {
  output <- match.arg(output)

  res <- mkt_data %>%
    dplyr::arrange(code, date) %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(
      .adv5      = ts_sum(.data[[volume_col]], 5) / 5,
      .sma26_adv = ts_sum(.adv5, 26) / 26,
      .corr98a   = correlation(.data[[vwap_col]], .sma26_adv, 5),
      .dl98a     = decay_linear(.corr98a, 7),
      .adv15     = ts_sum(.data[[volume_col]], 15) / 15
    ) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(
      .rk_o98   = cs_rank(.data[[open_col]]),
      .rk_adv98 = cs_rank(.adv15)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(
      .corr98b = correlation(.rk_o98, .rk_adv98, 21),
      .arg98   = ts_argmin(.corr98b, 9),
      .tsr98b  = ts_rank(.arg98, 7),
      .dl98b   = decay_linear(.tsr98b, 8)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(
      alpha098 = cs_rank(.dl98a) - cs_rank(.dl98b)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(
      -.adv5, -.sma26_adv, -.corr98a, -.dl98a, -.adv15,
      -.rk_o98, -.rk_adv98, -.corr98b, -.arg98, -.tsr98b, -.dl98b
    )

  if (!append) {
    res <- res %>% dplyr::select(date, code, name, alpha098)
  }

  if (output == "tibble") {
    res <- tibble::as_tibble(res)
  } else {
    res <- as.data.frame(res)
  }

  res
}
