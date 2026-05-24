#' Summarise tumor growth by treatment group and day
#'
#' This function calculates the mean tumor volume, standard deviation,
#' standard error of the mean (SEM), and number of tumors per treatment group
#' and measurement day.
#'
#' @param data A filtered tumor growth dataset, for example created with
#'   [filter_tumor_data()].
#'
#' @return A tibble with one row per treatment group and day, containing
#'   summary statistics for tumor volume.
#'
#' @examples
#' \dontrun{
#' tumor_data <- load_tumor_data("tumor_data.xlsx")
#' filtered_data <- filter_tumor_data(tumor_data)
#' tumor_summary <- summarise_tumor_growth(filtered_data)
#' }
#'
#' @export
summarise_tumor_growth <- function(data) {
  required_columns <- c("group_name", "day", "volume_mm3")

  missing_columns <- setdiff(required_columns, names(data))

  if (length(missing_columns) > 0) {
    stop(
      "The following required columns are missing: ",
      paste(missing_columns, collapse = ", "),
      call. = FALSE
    )
  }

  data |>
    dplyr::group_by(.data$group_name, .data$day) |>
    dplyr::summarise(
      mean_volume_mm3 = mean(.data$volume_mm3, na.rm = TRUE),
      sd_mm3 = stats::sd(.data$volume_mm3, na.rm = TRUE),
      sem_mm3 = stats::sd(.data$volume_mm3, na.rm = TRUE) / sqrt(dplyr::n()),
      n_tumors = dplyr::n(),
      .groups = "drop"
    ) |>
    dplyr::arrange(.data$group_name, .data$day)
}
