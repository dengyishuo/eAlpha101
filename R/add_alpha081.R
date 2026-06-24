#' Add Alpha #081 Factor
#'
#' @title Add Alpha #081 Factor
#'
#' @description
#' Alpha 081 compares the cross-sectional rank of the log product of doubly
#' ranked rolling correlations between vwap and medium-term average volume
#' against the rank of the rolling correlation between vwap rank and volume
#' rank, producing a binary long/short signal.
#'
#' @param mkt_data A data frame containing the required columns.
#' @param vwap_col Name of the vwap column (default "vwap").
#' @param volume_col Name of the volume column (default "volume").
#' @param append If TRUE, append the alpha column to the input data.
#'   If FALSE, return only date, code, name, and alpha081.
#' @param output Output type: "tibble" or "data.frame".
#'
#' @return A data frame or tibble with column \code{alpha081}.
#'
#' @export
#'
#' @importFrom dplyr arrange group_by mutate ungroup select
#' @importFrom tibble as_tibble
#'
#' @examples
#' data(alpha_sim_data)
#' result <- add_alpha081(alpha_sim_data)
add_alpha081 <- function(mkt_data,
                         vwap_col   = "vwap",
                         volume_col = "volume",
                         append     = TRUE,
                         output     = c("tibble", "data.frame")) {
  output <- match.arg(output)

  res <- mkt_data %>%
    dplyr::arrange(code, date) %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(
      .adv10   = ts_sum(.data[[volume_col]], 10) / 10,
      .tsadv50 = ts_sum(.adv10, 50)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(.corr81a = correlation(.data[[vwap_col]], .tsadv50, 8)) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(
      .rk81a = cs_rank(.corr81a),
      .rk81b = cs_rank(.rk81a)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(.pow81 = .rk81b^4) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(.rk81c = cs_rank(.pow81)) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(.prod81 = ts_product(.rk81c, 15)) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(
      .log81   = log(pmax(.prod81, 1e-10)),
      .rk81d   = cs_rank(.log81),
      .rk_vw81 = cs_rank(.data[[vwap_col]]),
      .rk_v81  = cs_rank(.data[[volume_col]])
    ) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(code) %>%
    dplyr::mutate(.corr81b = correlation(.rk_vw81, .rk_v81, 5)) %>%
    dplyr::ungroup() %>%
    dplyr::group_by(date) %>%
    dplyr::mutate(
      .rk81e   = cs_rank(.corr81b),
      alpha081 = as.integer(.rk81d < .rk81e) * -1L
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(
      -.adv10, -.tsadv50, -.corr81a, -.rk81a, -.rk81b, -.pow81,
      -.rk81c, -.prod81, -.log81, -.rk81d, -.rk_vw81, -.rk_v81,
      -.corr81b, -.rk81e
    )

  if (!append) {
    res <- res %>% dplyr::select(date, code, name, alpha081)
  }

  if (output == "tibble") {
    res <- tibble::as_tibble(res)
  } else {
    res <- as.data.frame(res)
  }

  res
}
