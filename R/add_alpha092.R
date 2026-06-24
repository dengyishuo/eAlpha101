#' Add Alpha #092 Factor
#'
#' @title Add Alpha #092 Factor
#'
#' @description
#' Alpha 092 takes the minimum of two time-series ranked decay-weighted signals:
#' one based on a binary condition comparing the midpoint plus close against low
#' plus open, and another based on the correlation between ranked low and ranked
#' average volume, blending intraday price structure with volume trend.
#'
#' @param mkt_data A data frame containing the required columns.
#' @param open_col Name of the open price column (default "open").
#' @param high_col Name of the high price column (default "high").
#' @param close_col Name of the close price column (default "close").
#' @param low_col Name of the low price column (default "low").
#' @param volume_col Name of the volume column (default "volume").
#' @param append If TRUE, append the alpha column to the input data.
#'   If FALSE, return only date, code, name, and alpha092.
#' @param output Output type: "tibble" or "data.frame".
#'
#' @return A data frame or tibble with column \code{alpha092}.
#'
#' @export
#'
#' @importFrom dplyr arrange group_by mutate ungroup select
#' @importFrom tibble as_tibble
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha092(alpha_sim_data)
add_alpha092 <- function(mkt_data,
                         open_col   = "open",
                         high_col   = "high",
                         close_col  = "close",
                         low_col    = "low",
                         volume_col = "volume",
                         append     = TRUE,
                         output     = c("tibble", "data.frame")) {
  output <- match.arg(output)

  res <- mkt_data %>%
    dplyr::arrange(code, date) %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(
      .adv30  = ts_sum(.data[[volume_col]], 30) / 30,
      .hl2_92 = (.data[[high_col]] + .data[[low_col]]) / 2,
      .cond92 = as.numeric((.hl2_92 + .data[[close_col]]) < (.data[[low_col]] + .data[[open_col]])),
      .dl92a  = decay_linear(.cond92, 15),
      .tsr92a = ts_rank(.dl92a, 19)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(
      .rk_l92   = cs_rank(.data[[low_col]]),
      .rk_adv92 = cs_rank(.adv30)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(
      .corr92  = correlation(.rk_l92, .rk_adv92, 8),
      .dl92b   = decay_linear(.corr92, 7),
      .tsr92b  = ts_rank(.dl92b, 7),
      alpha092 = pmin(.tsr92a, .tsr92b, na.rm = TRUE)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(
      -.adv30, -.hl2_92, -.cond92, -.dl92a, -.tsr92a,
      -.rk_l92, -.rk_adv92, -.corr92, -.dl92b, -.tsr92b
    )

  if (!append) {
    res <- res %>% dplyr::select(date, code, name, alpha092)
  }

  if (output == "tibble") {
    res <- tibble::as_tibble(res)
  } else {
    res <- as.data.frame(res)
  }

  res
}
