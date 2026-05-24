#' Load tumor growth data from an Excel file
#'
#' This function reads tumor growth data from an Excel file and prepares it for
#' downstream analysis. The input file should contain at least the columns
#' `group_code`, `group_name`, `mouse_id`, `day`, and `volume_mm3`.
#'
#' @param file Path to the Excel file containing tumor growth data.
#' @param sheet Sheet name or sheet number to read from the Excel file.
#'
#' @return A tibble with cleaned tumor growth data containing the columns
#'   `group_code`, `group_name`, `mouse_id`, `day`, and `volume_mm3`.
#'
#' @examples
#' \dontrun{
#' tumor_data <- load_tumor_data("tumor_data.xlsx")
#' head(tumor_data)
#' }
#'
#' @export
load_tumor_data <- function(file, sheet = 1) {
  if (!file.exists(file)) {
    stop("File does not exist: ", file, call. = FALSE)
  }

  tumor_data <- readxl::read_excel(path = file, sheet = sheet)

  tumor_data <- tumor_data |>
    dplyr::rename_with(tolower)

  required_columns <- c(
    "group_code",
    "group_name",
    "mouse_id",
    "day",
    "volume_mm3"
  )

  missing_columns <- setdiff(required_columns, names(tumor_data))

  if (length(missing_columns) > 0) {
    stop(
      "The following required columns are missing: ",
      paste(missing_columns, collapse = ", "),
      call. = FALSE
    )
  }

  tumor_data |>
    dplyr::mutate(
      group_code = as.character(.data$group_code),
      group_name = as.factor(.data$group_name),
      mouse_id = as.character(.data$mouse_id),
      day = as.numeric(.data$day),
      volume_mm3 = as.numeric(.data$volume_mm3)
    ) |>
    dplyr::select(
      .data$group_code,
      .data$group_name,
      .data$mouse_id,
      .data$day,
      .data$volume_mm3
    ) |>
    dplyr::arrange(
      .data$group_code,
      .data$mouse_id,
      .data$day
    )
}
