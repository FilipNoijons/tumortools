#' Plot individual tumor growth curves
#'
#' This function creates a line plot of individual tumor growth curves.
#' Each tumor is shown as a separate line. The plot can optionally be filtered
#' for one treatment group.
#'
#' @param data A filtered tumor growth dataset, for example created with
#'   [filter_tumor_data()].
#' @param group Optional treatment group name to plot. If `NULL`, all groups
#'   are shown.
#'
#' @return A ggplot object showing tumor volume over time for individual tumors.
#'
#' @examples
#' \dontrun{
#' tumor_data <- load_tumor_data("tumor_data.xlsx")
#' filtered_data <- filter_tumor_data(tumor_data)
#' plot_individual_tumors(filtered_data, group = "Control")
#' }
#'
#' @export
plot_individual_tumors <- function(data, group = NULL) {
  required_columns <- c("group_name", "mouse_id", "day", "volume_mm3")

  missing_columns <- setdiff(required_columns, names(data))

  if (length(missing_columns) > 0) {
    stop(
      "The following required columns are missing: ",
      paste(missing_columns, collapse = ", "),
      call. = FALSE
    )
  }

  plot_data <- data

  if (!is.null(group)) {
    plot_data <- plot_data |>
      dplyr::filter(.data$group_name == group)

    if (nrow(plot_data) == 0) {
      stop("No data found for group: ", group, call. = FALSE)
    }
  }

  plot_title <- if (is.null(group)) {
    "Individual tumor growth curves"
  } else {
    paste0(group, " - individual tumor growth curves")
  }

  ggplot2::ggplot(
    plot_data,
    ggplot2::aes(
      x = .data$day,
      y = .data$volume_mm3,
      group = .data$mouse_id,
      color = .data$mouse_id
    )
  ) +
    ggplot2::geom_line(linewidth = 1, alpha = 0.9) +
    ggplot2::geom_point(size = 2, alpha = 0.9) +
    ggplot2::scale_color_discrete(guide = "none") +
    ggplot2::labs(
      title = plot_title,
      x = "Time (days)",
      y = "Tumor volume (mm3)"
    ) +
    ggplot2::theme_classic(base_size = 12) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(face = "bold"),
      panel.grid.major.y = ggplot2::element_line(
        color = "grey90",
        linewidth = 0.25
      ),
      panel.grid.minor.y = ggplot2::element_blank()
    )
}
