#' Plot mean tumor growth per group with SEM
#'
#' This function creates a line plot showing the mean tumor volume per treatment
#' group over time. Error bars represent the standard error of the mean (SEM).
#' The input data should be a summary table created with
#' [summarise_tumor_growth()].
#'
#' @param data A summarized tumor growth dataset, for example created with
#'   [summarise_tumor_growth()].
#' @param palette Optional named vector with colors for each treatment group.
#'
#' @return A ggplot object showing mean tumor volume over time with SEM.
#'
#' @examples
#' \dontrun{
#' tumor_data <- load_tumor_data("tumor_data.xlsx")
#' filtered_data <- filter_tumor_data(tumor_data)
#' tumor_summary <- summarise_tumor_growth(filtered_data)
#' plot_group_mean_sem(tumor_summary)
#' }
#'
#' @export
plot_group_mean_sem <- function(data, palette = NULL) {
  required_columns <- c(
    "group_name",
    "day",
    "mean_volume_mm3",
    "sem_mm3"
  )

  missing_columns <- setdiff(required_columns, names(data))

  if (length(missing_columns) > 0) {
    stop(
      "The following required columns are missing: ",
      paste(missing_columns, collapse = ", "),
      call. = FALSE
    )
  }

  plot <- ggplot2::ggplot(
    data,
    ggplot2::aes(
      x = .data$day,
      y = .data$mean_volume_mm3,
      color = .data$group_name,
      shape = .data$group_name,
      group = .data$group_name
    )
  ) +
    ggplot2::geom_errorbar(
      ggplot2::aes(
        ymin = .data$mean_volume_mm3 - .data$sem_mm3,
        ymax = .data$mean_volume_mm3 + .data$sem_mm3
      ),
      width = 0.3,
      alpha = 0.9
    ) +
    ggplot2::geom_line(linewidth = 1) +
    ggplot2::geom_point(size = 3, alpha = 0.9) +
    ggplot2::labs(
      title = "Tumor growth by treatment group",
      subtitle = "Mean tumor volume +/- SEM",
      x = "Time (days)",
      y = "Tumor volume (mm3)",
      color = "Treatment group",
      shape = "Treatment group"
    ) +
    ggplot2::theme_classic(base_size = 12) +
    ggplot2::theme(
      legend.position = "top",
      plot.title = ggplot2::element_text(face = "bold"),
      panel.grid.major.y = ggplot2::element_line(
        color = "grey90",
        linewidth = 0.25
      ),
      panel.grid.minor.y = ggplot2::element_blank()
    )

  if (!is.null(palette)) {
    plot <- plot +
      ggplot2::scale_color_manual(values = palette)
  }

  plot
}
