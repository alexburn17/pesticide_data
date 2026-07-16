#' Summarize pesticide detections by chemical group
#'
#' Purpose:
#'   Uses a pesticide lookup table to group chemicals into broader classes,
#'   then calculates the number of detections and summed concentration in ppb.
#'
#' Inputs:
#'   data: Detection-level dataframe.
#'   lookup: Lookup table with pesticide and pesticide_group columns.
#'   pesticide_col: Name of pesticide column in data. Default is "pesticide".
#'   amount_col: Name of concentration column in data. Default is "pest_amount".
#'   group_col: Name of grouping column in lookup. Default is "pesticide_group".
#'   by_sample: Logical. If TRUE, also groups by sample ID.
#'   sample_col: Sample ID column. Default is "Sample.ID".
#'
#' Output:
#'   A summary table with pesticide group, number of detections, and summed ppb.
#'
summarize_pesticide_groups <- function(
  data,
  lookup,
  pesticide_col = "pesticide",
  amount_col = "pest_amount",
  group_col = "pesticide_group",
  by_sample = FALSE,
  sample_col = "Sample.ID"
) {
  
  dat <- data |>
    dplyr::left_join(
      lookup,
      by = setNames("pesticide", pesticide_col)
    ) |>
    dplyr::mutate(
      pesticide_group = dplyr::if_else(
        is.na(.data[[group_col]]),
        "Unclassified",
        .data[[group_col]]
      )
    )
  
  if (by_sample) {
    
    out <- dat |>
      dplyr::filter(
        !is.na(.data[[amount_col]]),
        .data[[amount_col]] > 0
      ) |>
      dplyr::group_by(
        .data[[sample_col]],
        pesticide_group
      ) |>
      dplyr::summarise(
        n_detections = dplyr::n(),
        summed_ppb = sum(.data[[amount_col]], na.rm = TRUE),
        n_unique_chemicals = dplyr::n_distinct(.data[[pesticide_col]]),
        chemicals_detected = paste(sort(unique(.data[[pesticide_col]])), collapse = ", "),
        .groups = "drop"
      ) |>
      dplyr::arrange(.data[[sample_col]], pesticide_group)
    
  } else {
    
    out <- dat |>
      dplyr::filter(
        !is.na(.data[[amount_col]]),
        .data[[amount_col]] > 0
      ) |>
      dplyr::group_by(pesticide_group) |>
      dplyr::summarise(
        n_detections = dplyr::n(),
        summed_ppb = sum(.data[[amount_col]], na.rm = TRUE),
        n_unique_chemicals = dplyr::n_distinct(.data[[pesticide_col]]),
        chemicals_detected = paste(sort(unique(.data[[pesticide_col]])), collapse = ", "),
        .groups = "drop"
      ) |>
      dplyr::arrange(desc(summed_ppb))
  }
  
  return(out)
}