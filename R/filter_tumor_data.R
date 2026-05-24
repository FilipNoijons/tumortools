#' Filter tumor growth data
#'
#' This function removes rows with missing tumor volume values from a tumor
#' growth dataset. Optionally, it can also remove tumors that have fewer than
#' a minimum number of measurement days.
#'
#' @param data A tumor growth dataset, for example created with
#'   [load_tumor_data()].
#' @param min_days Minimum number of unique measurement days required per
#'   tumor. Default is `NULL`, meaning no filtering based on number of days.
#'
#' @return A filtered tibble containing only valid tumor measurements.
#'
#' @examples
#' \dontrun{
#' tumor_data <- load_tumor_data("tumor_data.xlsx")
#' filtered_data <- filter_tumor_data(tumor_data)
#' }
#'
#' @export
filter_tumor_data <- function(data, min_days = NULL) {
  required_columns <- c("group_code", "group_name", "mouse_id", "day", "volume_mm3")

  missing_columns <- setdiff(required_columns, names(data))

  if (length(missing_columns) > 0) {
    stop(
      "The following required columns are missing: ",
      paste(missing_columns, collapse = ", "),
      call. = FALSE
    )
  }

  filtered_data <- data |>
    dplyr::filter(!is.na(.data$volume_mm3))

  if (!is.null(min_days)) {
    valid_mice <- filtered_data |>
      dplyr::group_by(.data$mouse_id) |>
      dplyr::summarise(
        n_days = dplyr::n_distinct(.data$day),
        .groups = "drop"
      ) |>
      dplyr::filter(.data$n_days >= min_days) |>
      dplyr::pull(.data$mouse_id)

    filtered_data <- filtered_data |>
      dplyr::filter(.data$mouse_id %in% valid_mice)
  }

  filtered_data |>
    dplyr::arrange(.data$group_code, .data$mouse_id, .data$day)
}
