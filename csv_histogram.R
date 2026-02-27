read_clean_plot_histogram <- function(file_path, column_name, bins = 30, histogram_title = NULL) {
  if (!file.exists(file_path)) {
    stop(sprintf("File does not exist: %s", file_path))
  }

  data <- read.csv(file_path, stringsAsFactors = FALSE)

  clean_data <- na.omit(data)

  if (!(column_name %in% names(clean_data))) {
    stop(sprintf("Column '%s' was not found in the CSV file.", column_name))
  }

  if (!is.numeric(clean_data[[column_name]])) {
    stop(sprintf("Column '%s' must be numeric to plot a histogram.", column_name))
  }

  if (is.null(histogram_title)) {
    histogram_title <- sprintf("Histogram of %s", column_name)
  }

  hist(
    clean_data[[column_name]],
    breaks = bins,
    main = histogram_title,
    xlab = column_name,
    col = "skyblue",
    border = "white"
  )

  invisible(clean_data)
}
