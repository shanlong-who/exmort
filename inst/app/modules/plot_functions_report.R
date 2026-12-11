# Plot Functions for HTML Report Export (WHO WPRO Palette)
library(ggplot2)
library(dplyr)
library(scales)
library(RColorBrewer)
library(base64enc)

create_plots_html <- function(total_predictions, selected_models) {
  source_module("modules/plot_functions/plot_utils.R")

  if ("CAUSE" %in% names(total_predictions) && any(total_predictions$CAUSE != "Total")) {
    data <- total_predictions |> filter(Model %in% selected_models)
    if (!nrow(data)) return("<p>No data available for the selected models.</p>")
    data$TimePoint <- as.Date(sprintf("%04d-%02d-15", data$YEAR, data$PERIOD))
    headings <- c(ACM = "Recorded and expected deaths", ED_line = "Excess deaths", EP_line = "P-score")
    images <- lapply(names(headings), function(type) {
      plot <- create_mortality_plot(data, type, data$SEX[1], data$AGE_GROUP[1])
      if (requireNamespace("DSIR", quietly = TRUE)) plot <- plot + DSIR::theme_dsi()
      path <- tempfile(fileext = ".png")
      ggsave(path, plot, width = 11, height = 6.5, dpi = 130)
      paste0(
        "<h3>", headings[[type]], "</h3><img alt='", headings[[type]],
        "' src='data:image/png;base64,", base64enc::base64encode(path),
        "' style='max-width:100%;height:auto;border:1px solid #E2E8F0;border-radius:8px;margin-bottom:16px;' />"
      )
    })
    return(paste(unlist(images), collapse = ""))
  }

  if (nrow(total_predictions) == 0) {
    return("<p>No data available for plotting.</p>")
  }

  data <- total_predictions %>% filter(Model %in% selected_models)
  if (nrow(data) == 0) {
    return("<p>No data available for the selected models.</p>")
  }

  max_p <- max(data$PERIOD, na.rm = TRUE)
  data <- data %>%
    mutate(TimePoint = case_when(
      max_p > 12 ~ as.Date(paste(YEAR, 1, 1, sep = "-")) + lubridate::weeks(PERIOD - 1) + lubridate::days(3),
      TRUE ~ as.Date(paste(YEAR, PERIOD, 15, sep = "-"))
    ))

  headings <- c(ACM = "All Cause Mortality", ED_bar = "Excess Deaths", EP_bar = "P-Score")
  tryCatch({
    images <- lapply(names(headings), function(type) {
      plot <- create_mortality_plot(data, type, data$SEX[1], data$AGE_GROUP[1], for_plotly = FALSE)
      path <- tempfile(fileext = ".png")
      ggsave(path, plot, width = 11, height = 6.5, dpi = 130)
      paste0(
        "<h3>", headings[[type]], "</h3>",
        "<div style='text-align: center; margin-bottom: 20px;'>",
        "<img src='data:image/png;base64,", base64enc::base64encode(path),
        "' style='max-width: 100%; height: auto; border: 1px solid #E2E8F0; border-radius: 8px;' />",
        "</div>"
      )
    })
    paste(unlist(images), collapse = "")
  }, error = function(e) {
    paste0("<p>Unable to generate plots. Error: ", htmltools::htmlEscape(e$message), "</p>")
  })
}
