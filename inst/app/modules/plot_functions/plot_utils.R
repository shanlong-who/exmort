# plot_utils.R
# WHO WPRO + Okabe-Ito Publication-Ready Plotting Utilities (ggplot2 & plotly)

if (!exists("em_ui", mode = "function")) source_module("modules/interface_language.R")
library(ggplot2)
library(dplyr)
library(RColorBrewer)
library(plotly)

# Unified WHO + Okabe-Ito colorblind-safe model palette
get_model_colors <- function() {
  return(c(
    "Negative Binomial Regression" = "#0072B2",
    "Historical Average" = "#D97706",
    "Historical Average and Trend Model" = "#DC2626",
    "Quasi-Poisson Model" = "#059669",
    "Zero Inflated Poisson Model" = "#7C3AED",
    "ARIMA/SARIMA Model" = "#0284C7",
    "GAM Spline Model" = "#CC79A7",
    "Karlinsky-Kobak Model" = "#56B4E9",
    "BSTS Model" = "#EA580C",
    "State Space Model" = "#4F46E5"
  ))
}

extract_event_data <- function(data) {
  if ("event_index" %in% names(data) && "event_name" %in% names(data)) {
    event_data <- data %>%
      filter(!is.na(event_index), event_index != "0", !is.na(event_name)) %>%
      group_by(event_index, event_name) %>%
      summarise(
        start_time = min(TimePoint, na.rm = TRUE),
        end_time = max(TimePoint, na.rm = TRUE),
        .groups = "drop"
      )

    if (nrow(event_data) > 0) {
      pal <- c("#0EA5E9", "#F59E0B", "#10B981", "#8B5CF6", "#EC4899", "#6366F1")
      event_colors <- rep(pal, length.out = nrow(event_data))
      names(event_colors) <- unique(event_data$event_name)
      attr(event_data, "event_colors") <- event_colors
    }

    return(event_data)
  }
  return(NULL)
}

format_time_labels <- function(dates, data) {
  max_period <- max(data$PERIOD, na.rm = TRUE)
  if (identical(data$WM_IDENTIFIER[1], "Week") || max_period > 12) {
    sapply(dates, function(d) {
      year <- lubridate::isoyear(d)
      week <- lubridate::isoweek(d)
      sprintf("%s-W%02d", year, week)
    })
  } else {
    format(dates, "%Y-%m")
  }
}

create_mortality_plot <- function(data, plot_type = c("ACM", "ED_bar", "ED_line", "EP_bar", "EP_line"),
                                  selected_sex, selected_age_group, for_plotly = FALSE) {
  plot_type <- match.arg(plot_type)
  if (is.null(data) || nrow(data) == 0) {
    if (for_plotly) {
      return(plot_ly() %>%
        add_annotations(text = em_tr("No data available for selected filters."), x = 0.5, y = 0.5, showarrow = FALSE))
    } else {
      return(ggplot() +
        annotate("text", x = 0.5, y = 0.5, label = em_tr("No data available for selected filters.")) +
        theme_void())
    }
  }

  data <- data %>%
    filter(!is.na(NO_DEATHS), if (plot_type %in% c("EP_bar", "EP_line")) EXP_DEATHS > 1e-6 else TRUE) %>%
    mutate(
      EXCESS_DEATHS = NO_DEATHS - EXP_DEATHS,
      P_SCORE = if (plot_type %in% c("EP_bar", "EP_line")) (EXCESS_DEATHS / EXP_DEATHS) * 100 else NA_real_
    )

  if (nrow(data) == 0) {
    if (for_plotly) {
      return(plot_ly() %>%
        add_annotations(text = em_tr("No data with reported deaths available."), x = 0.5, y = 0.5, showarrow = FALSE))
    } else {
      return(ggplot() +
        annotate("text", x = 0.5, y = 0.5, label = em_tr("No data with reported deaths available.")) +
        theme_void())
    }
  }

  has_ci <- "LOWER_LIMIT" %in% names(data) && "UPPER_LIMIT" %in% names(data)
  if (plot_type %in% c("EP_bar","EP_line") && "P_LOWER" %in% names(data) && all(is.na(data$P_LOWER))) has_ci <- FALSE
  if (has_ci) {
    data <- data %>%
      mutate(
        EXCESS_LOWER = NO_DEATHS - UPPER_LIMIT,
        EXCESS_UPPER = NO_DEATHS - LOWER_LIMIT,
        P_SCORE_LOWER = if (plot_type %in% c("EP_bar", "EP_line")) {
          if ("P_LOWER" %in% names(data)) P_LOWER else (NO_DEATHS - UPPER_LIMIT) / EXP_DEATHS * 100
        } else NA_real_,
        P_SCORE_UPPER = if (plot_type %in% c("EP_bar", "EP_line")) {
          if ("P_UPPER" %in% names(data)) P_UPPER else (NO_DEATHS - LOWER_LIMIT) / EXP_DEATHS * 100
        } else NA_real_
      )
  }

  if (plot_type == "ACM") {
    y_min <- min(data$NO_DEATHS, data$EXP_DEATHS, na.rm = TRUE)
    y_max <- max(data$NO_DEATHS, data$EXP_DEATHS, na.rm = TRUE)
    if (has_ci) {
      y_min <- min(y_min, min(data$LOWER_LIMIT, na.rm = TRUE))
      y_max <- max(y_max, max(data$UPPER_LIMIT, na.rm = TRUE))
    }
    y_range <- max(y_max - y_min, 1)
    y_min <- max(0, y_min - 0.08 * y_range)
    y_max <- y_max + 0.12 * y_range
  } else if (plot_type %in% c("ED_bar", "ED_line")) {
    y_min <- min(data$EXCESS_DEATHS, 0, na.rm = TRUE)
    y_max <- max(data$EXCESS_DEATHS, 0, na.rm = TRUE)
    if (has_ci) {
      y_min <- min(y_min, min(data$EXCESS_LOWER, na.rm = TRUE))
      y_max <- max(y_max, max(data$EXCESS_UPPER, na.rm = TRUE))
    }
    y_min <- y_min * 1.12
    y_max <- y_max * 1.14
  } else if (plot_type %in% c("EP_bar", "EP_line")) {
    y_min <- min(data$P_SCORE, 0, na.rm = TRUE)
    y_max <- max(data$P_SCORE, 0, na.rm = TRUE)
    if (has_ci) {
      y_min <- min(y_min, min(data$P_SCORE_LOWER, na.rm = TRUE))
      y_max <- max(y_max, max(data$P_SCORE_UPPER, na.rm = TRUE))
    }
    y_min <- y_min * 1.12
    y_max <- y_max * 1.14
  }

  event_data <- extract_event_data(data)
  event_colors <- if (!is.null(event_data)) attr(event_data, "event_colors") else NULL

  date_range <- range(data$TimePoint, na.rm = TRUE)
  time_breaks <- if (date_range[1] < date_range[2]) seq(date_range[1], date_range[2], by = if (diff(as.numeric(date_range)) > 3650) "2 years" else if (diff(as.numeric(date_range)) > 1095) "1 year" else "3 months") else date_range[1]

  cause_mode <- "CAUSE" %in% names(data) && any(data$CAUSE != "Total")
  title <- switch(plot_type,
    ACM = if (cause_mode) "Deaths: Recorded vs. Expected" else "All Cause Mortality: Recorded vs. Expected",
    ED_bar = em_tr("Excess Deaths"),
    ED_line = "Excess Deaths (Line Plot)",
    EP_bar = "P-Score of Excess Deaths (%)",
    EP_line = "P-Score (Line Plot)"
  )
  title <- em_tr(title)
  subtitle <- paste(em_tr("Sex:"), em_stratum(selected_sex), em_tr("| Age Group:"), em_stratum(selected_age_group))
  if (cause_mode) {
    subtitle <- paste(
      paste(unique(data$COUNTRY), collapse = ", "),
      paste(unique(data$CAUSE), collapse = ", "),
      subtitle,
      sep = " | "
    )
  }
  interval_label <- if (!plot_type %in% c("EP_bar", "EP_line")) "95% prediction interval" else "95% CI"
  interval_label <- em_tr(interval_label)
  ci_caption <- if (has_ci) sprintf(em_tr("Note: Intervals show %s."), interval_label) else NULL

  model_colors <- get_model_colors()

  if (for_plotly) {
    p <- plot_ly(type = "scatter", mode = "lines")

    if (plot_type == "ACM") {
      recorded_data <- data %>%
        distinct(TimePoint, NO_DEATHS) %>%
        arrange(TimePoint) %>%
        mutate(hover_text = paste(
          em_tr("Time:"), format(TimePoint, "%Y-%m-%d"),
          em_tr("<br>Recorded Deaths:"), format(round(NO_DEATHS), big.mark = ",")
        ))
      p <- p %>%
        add_trace(
          data = recorded_data,
          x = ~TimePoint,
          y = ~NO_DEATHS,
          name = em_tr("Recorded"),
          type = "scatter",
          mode = "lines",
          line = list(color = "#0F172A", width = 2.3),
          hoverinfo = "text",
          text = ~hover_text
        )

      for (model_name in unique(data$Model)) {
        model_data <- data %>%
          filter(Model == model_name) %>%
          mutate(hover_text = if (has_ci) {
            paste0(
              em_tr("Time: "), format(TimePoint, "%Y-%m-%d"),
              em_tr("<br>Model: "), em_tr(Model),
              em_tr("<br>Expected Deaths: "), format(round(EXP_DEATHS, 2), big.mark = ","),
              "<br>", interval_label, ": ", format(round(LOWER_LIMIT, 2), big.mark = ","), " – ", format(round(UPPER_LIMIT, 2), big.mark = ",")
            )
          } else {
            paste0(
              em_tr("Time: "), format(TimePoint, "%Y-%m-%d"),
              em_tr("<br>Model: "), em_tr(Model),
              em_tr("<br>Expected Deaths: "), format(round(EXP_DEATHS, 2), big.mark = ",")
            )
          })
        line_color <- model_colors[model_name] %||% "#64748B"
        line_dash <- switch(model_name,
          "Historical Average" = "dash",
          "Historical Average and Trend Model" = "dot",
          "GAM Spline Model" = "longdash",
          "Karlinsky-Kobak Model" = "dashdot",
          "solid"
        )
        if (has_ci) {
          p <- p %>%
            add_ribbons(
              data = model_data,
              x = ~TimePoint,
              ymin = ~LOWER_LIMIT,
              ymax = ~UPPER_LIMIT,
              name = paste(em_tr(model_name), interval_label),
              line = list(color = "transparent"),
              fillcolor = adjustcolor(line_color, alpha.f = 0.16),
              showlegend = FALSE,
              hoverinfo = "none"
            )
        }
        p <- p %>%
          add_trace(
            data = model_data,
            x = ~TimePoint,
            y = ~EXP_DEATHS,
            name = paste(em_tr(model_name), em_tr("Expected")),
            type = "scatter",
            mode = "lines",
            line = list(color = line_color, width = 2, dash = line_dash),
            hoverinfo = "text",
            text = ~hover_text
          )
      }
    } else if (plot_type %in% c("ED_bar", "EP_bar")) {
      for (model_name in unique(data$Model)) {
        model_data <- data %>%
          filter(Model == model_name) %>%
          mutate(hover_text = if (has_ci) {
            paste0(
              em_tr("Time: "), format(TimePoint, "%Y-%m-%d"),
              em_tr("<br>Model: "), em_tr(Model),
              "<br>", if (plot_type == "ED_bar") em_tr("Excess Deaths: ") else em_tr("P-Score: "),
              round(if (plot_type == "ED_bar") EXCESS_DEATHS else P_SCORE, 2),
              if (plot_type == "EP_bar") "%" else "",
              "<br>", interval_label, ": ",
              round(if (plot_type == "ED_bar") EXCESS_LOWER else P_SCORE_LOWER, 2), " – ",
              round(if (plot_type == "ED_bar") EXCESS_UPPER else P_SCORE_UPPER, 2),
              if (plot_type == "EP_bar") "%" else ""
            )
          } else {
            paste0(
              em_tr("Time: "), format(TimePoint, "%Y-%m-%d"),
              em_tr("<br>Model: "), em_tr(Model),
              "<br>", if (plot_type == "ED_bar") em_tr("Excess Deaths: ") else em_tr("P-Score: "),
              round(if (plot_type == "ED_bar") EXCESS_DEATHS else P_SCORE, 2),
              if (plot_type == "EP_bar") "%" else ""
            )
          })
        bar_color <- model_colors[model_name] %||% "#64748B"
        p <- p %>%
          add_bars(
            data = model_data,
            x = ~TimePoint,
            y = if (plot_type == "ED_bar") ~EXCESS_DEATHS else ~P_SCORE,
            name = em_tr(model_name),
            marker = list(color = adjustcolor(bar_color, alpha.f = 0.85)),
            hoverinfo = "text",
            text = ~hover_text,
            error_y = if (has_ci) {
              list(
                type = "data",
                array = model_data[[if (plot_type == "ED_bar") "EXCESS_UPPER" else "P_SCORE_UPPER"]] - model_data[[if (plot_type == "ED_bar") "EXCESS_DEATHS" else "P_SCORE"]],
                arrayminus = model_data[[if (plot_type == "ED_bar") "EXCESS_DEATHS" else "P_SCORE"]] - model_data[[if (plot_type == "ED_bar") "EXCESS_LOWER" else "P_SCORE_LOWER"]],
                color = "#475569",
                thickness = 1,
                width = 3
              )
            } else NULL
          )
      }
      p <- p %>%
        add_trace(
          x = c(min(data$TimePoint, na.rm = TRUE), max(data$TimePoint, na.rm = TRUE)),
          y = c(0, 0),
          type = "scatter",
          mode = "lines",
          line = list(color = "#334155", dash = "dash", width = 1.2),
          showlegend = FALSE,
          hoverinfo = "none"
        )
    } else if (plot_type %in% c("ED_line", "EP_line")) {
      for (model_name in unique(data$Model)) {
        model_data <- data %>%
          filter(Model == model_name) %>%
          mutate(hover_text = if (has_ci) {
            paste0(
              em_tr("Time: "), format(TimePoint, "%Y-%m-%d"),
              em_tr("<br>Model: "), em_tr(Model),
              "<br>", if (plot_type == "ED_line") em_tr("Excess Deaths: ") else em_tr("P-Score: "),
              round(if (plot_type == "ED_line") EXCESS_DEATHS else P_SCORE, 2),
              if (plot_type == "EP_line") "%" else "",
              "<br>", interval_label, ": ",
              round(if (plot_type == "ED_line") EXCESS_LOWER else P_SCORE_LOWER, 2), " – ",
              round(if (plot_type == "ED_line") EXCESS_UPPER else P_SCORE_UPPER, 2),
              if (plot_type == "EP_line") "%" else ""
            )
          } else {
            paste(
              em_tr("Time:"), format(TimePoint, "%Y-%m-%d"),
              em_tr("<br>Model:"), em_tr(Model),
              "<br>", if (plot_type == "ED_line") em_tr("Excess Deaths:") else em_tr("P-Score:"),
              round(if (plot_type == "ED_line") EXCESS_DEATHS else P_SCORE, 2),
              if (plot_type == "EP_line") "%" else ""
            )
          })
        line_color <- model_colors[model_name] %||% "#64748B"
        line_dash <- switch(model_name,
          "Historical Average" = "dash",
          "Historical Average and Trend Model" = "dot",
          "GAM Spline Model" = "longdash",
          "Karlinsky-Kobak Model" = "dashdot",
          "solid"
        )
        if (has_ci) {
          p <- p %>%
            add_ribbons(
              data = model_data,
              x = ~TimePoint,
              ymin = if (plot_type == "ED_line") ~EXCESS_LOWER else ~P_SCORE_LOWER,
              ymax = if (plot_type == "ED_line") ~EXCESS_UPPER else ~P_SCORE_UPPER,
              name = paste(em_tr(model_name), interval_label),
              line = list(color = "transparent"),
              fillcolor = adjustcolor(line_color, alpha.f = 0.16),
              showlegend = FALSE,
              hoverinfo = "none"
            )
        }
        p <- p %>%
          add_trace(
            data = model_data,
            x = ~TimePoint,
            y = if (plot_type == "ED_line") ~EXCESS_DEATHS else ~P_SCORE,
            name = em_tr(model_name),
            type = "scatter",
            mode = "lines",
            line = list(color = line_color, width = 2.1, dash = line_dash),
            hoverinfo = "text",
            text = ~hover_text
          )
      }
      p <- p %>%
        add_trace(
          x = c(min(data$TimePoint, na.rm = TRUE), max(data$TimePoint, na.rm = TRUE)),
          y = c(0, 0),
          type = "scatter",
          mode = "lines",
          line = list(color = "#334155", dash = "dash", width = 1.2),
          showlegend = FALSE,
          hoverinfo = "none"
        )
    }

    shapes <- list()
    annotations <- list()
    if (!is.null(event_data) && nrow(event_data) > 0) {
      for (i in seq_len(nrow(event_data))) {
        color_index <- ((i - 1) %% length(event_colors)) + 1
        shapes[[i]] <- list(
          type = "rect",
          x0 = event_data$start_time[i],
          x1 = event_data$end_time[i],
          y0 = y_min,
          y1 = y_max,
          fillcolor = event_colors[color_index],
          opacity = 0.08,
          line = list(color = event_colors[color_index], width = 0.5, dash = "dot"),
          layer = "below",
          editable = FALSE
        )
        annotations[[i]] <- list(
          x = date_midpoint(event_data$start_time[i], event_data$end_time[i]),
          y = y_max * 0.96,
          text = paste0("<b>", htmltools::htmlEscape(event_data$event_name[i]), "</b>"),
          showarrow = FALSE,
          font = list(color = "#00205C", size = 11),
          bgcolor = "rgba(255,255,255,0.8)",
          borderpad = 3,
          xref = "x",
          yref = "y"
        )
      }
    }

    p <- p %>%
      layout(
        title = list(
          text = paste0("<b>", title, "</b><br><span style='font-size:12.5px;color:#64748B;'>", htmltools::htmlEscape(subtitle), "</span>"),
          font = list(size = 15, color = "#00205C"),
          x = 0.01
        ),
        paper_bgcolor = "#FFFFFF",
        plot_bgcolor = "#FFFFFF",
        margin = list(t = 68, b = 75, l = 65, r = 24),
        xaxis = list(
          title = em_tr("Time"),
          tickangle = 35,
          tickvals = time_breaks,
          ticktext = format_time_labels(time_breaks, data),
          gridcolor = "#F1F5F9",
          linecolor = "#CBD5E1"
        ),
        yaxis = list(
          title = switch(plot_type,
            ACM = em_tr("Number of Deaths"),
            ED_bar = em_tr("Excess Deaths"),
            ED_line = em_tr("Excess Deaths"),
            EP_bar = em_tr("P-Score (%)"),
            EP_line = em_tr("P-Score (%)")
          ),
          range = c(y_min, y_max),
          gridcolor = "#F1F5F9",
          zerolinecolor = "#CBD5E1"
        ),
        shapes = shapes,
        annotations = annotations,
        barmode = if (plot_type %in% c("ED_bar", "EP_bar")) "group" else NULL,
        legend = list(orientation = "h", y = -0.22, x = 0),
        hovermode = "x unified"
      )

    return(p)
  } else {
    # Publication-ready ggplot2 rendering (PDF exports & static reports)
    p <- ggplot(data, aes(x = TimePoint))

    if (!is.null(event_data) && nrow(event_data) > 0) {
      p <- p +
        geom_rect(
          data = event_data,
          aes(xmin = start_time, xmax = end_time, ymin = y_min, ymax = y_max, fill = event_name),
          alpha = 0.08,
          inherit.aes = FALSE
        ) +
        geom_text(
          data = event_data,
          aes(x = start_time + (end_time - start_time) / 2, y = y_max * 0.95, label = event_name),
          hjust = 0.5, vjust = -0.3, size = 3.2, fontface = "bold", color = "#00205C",
          inherit.aes = FALSE
        )
    }

    if (plot_type == "ACM") {
      if (has_ci) {
        p <- p + geom_ribbon(aes(ymin = LOWER_LIMIT, ymax = UPPER_LIMIT, fill = Model), alpha = 0.16)
      }
      p <- p +
        geom_line(aes(y = NO_DEATHS, color = "Recorded"), linewidth = 1.05) +
        geom_line(aes(y = EXP_DEATHS, color = Model, linetype = Model), linewidth = 0.9)
    } else if (plot_type %in% c("ED_bar", "EP_bar")) {
      p <- p +
        geom_col(
          aes(y = if (plot_type == "ED_bar") EXCESS_DEATHS else P_SCORE, fill = Model),
          position = "dodge", width = if (identical(data$WM_IDENTIFIER[1], "Week")) 6 else 24, alpha = 0.85
        )
      if (has_ci) {
        p <- p +
          geom_errorbar(
            aes(
              ymin = if (plot_type == "ED_bar") EXCESS_LOWER else P_SCORE_LOWER,
              ymax = if (plot_type == "ED_bar") EXCESS_UPPER else P_SCORE_UPPER,
              group = Model
            ),
            position = position_dodge(if (identical(data$WM_IDENTIFIER[1], "Week")) 6 else 24), width = 5, color = "#475569", linewidth = 0.4, na.rm = TRUE
          )
      }
      p <- p + geom_hline(yintercept = 0, linetype = "dashed", color = "#334155")
    } else if (plot_type %in% c("ED_line", "EP_line")) {
      if (has_ci) {
        p <- p +
          geom_ribbon(
            aes(
              ymin = if (plot_type == "ED_line") EXCESS_LOWER else P_SCORE_LOWER,
              ymax = if (plot_type == "ED_line") EXCESS_UPPER else P_SCORE_UPPER,
              fill = Model
            ),
            alpha = 0.16, color = NA
          )
      }
      p <- p +
        geom_line(aes(y = if (plot_type == "ED_line") EXCESS_DEATHS else P_SCORE, color = Model, linetype = Model), linewidth = 0.95) +
        geom_hline(yintercept = 0, linetype = "dashed", color = "#334155")
    }

    p <- p +
      scale_x_date(breaks = time_breaks, labels = function(x) format_time_labels(x, data), expand = expansion(mult = 0.02)) +
      scale_y_continuous(
        limits = c(y_min, y_max),
        labels = if (plot_type %in% c("EP_bar", "EP_line")) scales::percent_format(scale = 1) else scales::number_format(big.mark = ",")
      ) +
      (if (!plot_type %in% c("ED_bar", "EP_bar")) scale_color_manual(
        name = em_tr("Series"),
        labels = em_tr,
        values = c("Recorded" = "#0F172A", model_colors),
        breaks = c("Recorded", names(model_colors))
      )) +
      scale_fill_manual(
        name = interval_label,
        labels = em_tr,
        values = c(model_colors, event_colors),
        breaks = names(model_colors)
      ) +
      scale_linetype_manual(
        name = "Series",
        values = c(
          "Historical Average" = "dashed",
          "Negative Binomial Regression" = "solid",
          "Quasi-Poisson Model" = "longdash",
          "Zero Inflated Poisson Model" = "twodash",
          "BSTS Model" = "solid",
          "State Space Model" = "solid",
          "ARIMA/SARIMA Model" = "solid",
          "GAM Spline Model" = "longdash",
          "Karlinsky-Kobak Model" = "dotdash",
          "Historical Average and Trend Model" = "dotdash"
        ),
        guide = "none"
      ) +
      labs(
        title = title,
        subtitle = subtitle,
        caption = ci_caption,
        x = em_tr("Time"),
        y = switch(plot_type,
          ACM = em_tr("Number of Deaths"),
          ED_bar = em_tr("Excess Deaths"),
          ED_line = em_tr("Excess Deaths"),
          EP_bar = em_tr("P-Score (%)"),
          EP_line = em_tr("P-Score (%)")
        )
      ) +
      theme_minimal(base_size = 12) +
      theme(
        axis.text.x = element_text(angle = 35, hjust = 1, color = "#475569"),
        axis.text.y = element_text(color = "#475569"),
        panel.grid.minor = element_blank(),
        panel.grid.major = element_line(color = "#F1F5F9"),
        legend.position = "bottom",
        plot.title = element_text(size = 14, face = "bold", color = "#00205C"),
        plot.subtitle = element_text(size = 10.5, color = "#64748B"),
        plot.caption = element_text(size = 9.5, color = "#64748B")
      )

    if (dplyr::n_distinct(data$Model) > 2L) {
      p <- p + guides(fill = guide_legend(ncol = 2), colour = guide_legend(ncol = 2)) +
        theme(legend.box = "vertical")
    }
    return(p)
  }
}

date_midpoint <- function(date1, date2) {
  date1_num <- if (inherits(date1, "Date") || inherits(date1, "POSIXt")) as.numeric(date1) else date1
  date2_num <- if (inherits(date2, "Date") || inherits(date2, "POSIXt")) as.numeric(date2) else date2
  mid_num <- (date1_num + date2_num) / 2
  if (inherits(date1, "Date")) {
    return(as.Date(mid_num, origin = "1970-01-01"))
  } else if (inherits(date1, "POSIXt")) {
    return(as.POSIXct(mid_num, origin = "1970-01-01"))
  } else {
    return(mid_num)
  }
}
