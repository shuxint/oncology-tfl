panel <- function(title, ..., action = NULL) {
  tags$section(class = "tfl-panel",
    div(class = "panel-top", h2(title), action), ...)
}

metric <- function(label, value) {
  div(class = "metric", span(class = "metric-label", label), strong(class = "metric-value", value))
}

download_link <- function(id, label = "CSV") {
  downloadButton(id, label, class = "export-btn", icon = NULL)
}

compact_table <- function(data) {
  div(class = "risk-wrap", tags$table(class = "risk-table",
    tags$thead(tags$tr(lapply(names(data), function(name) tags$th(name, scope = "col")))),
    tags$tbody(lapply(seq_len(nrow(data)), function(i) {
      tags$tr(tags$th(data[[1L]][i], scope = "row"), lapply(data[-1L], function(column) tags$td(column[i])))
    }))))
}

listing_table <- function(data) {
  DT::datatable(data, rownames = FALSE, escape = TRUE, selection = "none",
    class = "stripe hover compact", options = list(
      dom = "ftip", pageLength = 12, scrollX = TRUE, autoWidth = TRUE,
      language = list(search = "Filter rows", zeroRecords = "No matching records")))
}

plot_frame <- function(plot, ...) {
  plot <- plotly::layout(plot, ..., paper_bgcolor = "transparent", plot_bgcolor = "transparent",
    font = list(family = "-apple-system, BlinkMacSystemFont, Segoe UI, sans-serif", color = "#47566c", size = 12))
  plotly::config(plot, displayModeBar = FALSE, displaylogo = FALSE, responsive = TRUE)
}

km_plot <- function(fit, show_censors = FALSE) {
  plot <- plotly::plot_ly()
  for (arm in names(fit$curves)) {
    curve <- fit$curves[[arm]]
    plot <- plotly::add_lines(plot, x = curve$Day, y = curve$Survival, name = arm,
      line = list(color = arm_colors[[arm]], dash = arm_lines[[arm]], shape = "hv", width = 2.5),
      text = sprintf("%s<br>Day %d · Survival %.1f%%", arm, curve$Day, 100 * curve$Survival),
      hoverinfo = "text", legendgroup = arm, showlegend = FALSE)
    if (show_censors) {
      censored <- curve[curve$Censored > 0, , drop = FALSE]
      if (nrow(censored)) {
        plot <- plotly::add_markers(plot, x = censored$Day, y = censored$Survival, name = arm,
          marker = list(color = arm_colors[[arm]], symbol = "line-ns-open", size = 7),
          text = sprintf("%s<br>Day %d · Censored %d", arm, censored$Day, censored$Censored),
          hoverinfo = "text", legendgroup = arm, showlegend = FALSE)
      }
    }
  }
  plot_frame(plot, margin = list(l = 50, r = 14, b = 45, t = 13),
    xaxis = list(title = "Days", range = c(0, 220), tickvals = fit$times, fixedrange = TRUE, showgrid = FALSE),
    yaxis = list(title = "Survival probability", range = c(0, 1.045), tickformat = ".0%",
      dtick = 0.25, fixedrange = TRUE, gridcolor = "#e9edf5", zeroline = FALSE), hovermode = "closest")
}

ae_plot <- function(data) {
  plot <- plotly::plot_ly()
  for (arm in intersect(names(arm_colors), data$Arm)) {
    x <- data[data$Arm == arm, , drop = FALSE]
    plot <- plotly::add_bars(plot, x = x$Percent, y = x$Term, name = arm, orientation = "h",
      marker = list(color = arm_colors[[arm]]), showlegend = FALSE,
      text = sprintf("%s · %s<br>%d / %d participants (%.1f%%)", x$Term, arm,
        x$Participants, x$Denominator, x$Percent), hoverinfo = "text")
  }
  plot_frame(plot, barmode = "group", bargap = 0.34, margin = list(l = 172, r = 14, b = 37, t = 10),
    xaxis = list(ticksuffix = "%", fixedrange = TRUE, gridcolor = "#e9edf5", zeroline = FALSE, rangemode = "tozero"),
    yaxis = list(title = "", categoryorder = "array", categoryarray = rev(unique(data$Term)), fixedrange = TRUE))
}

arm_key <- function(arms, lines = FALSE) {
  div(class = "arm-key", lapply(intersect(names(arm_colors), arms), function(arm) {
    style <- if (lines) {
      pattern <- c(solid = "solid", dash = "dashed", dot = "dotted")
      paste0("border-top: 2px ", pattern[[arm_lines[[arm]]]], " ", arm_colors[[arm]])
    } else paste0("background:", arm_colors[[arm]])
    span(span(class = if (lines) "arm-stroke" else "arm-swatch", style = style), arm)
  }))
}

risk_table <- function(fit) {
  table <- tags$table(class = "risk-table", tags$caption("Participants at risk by day"),
    tags$thead(tags$tr(tags$th("Arm", scope = "col"), lapply(fit$times, function(t) tags$th(t, scope = "col")))),
    tags$tbody(lapply(names(fit$risk), function(arm) {
      tags$tr(tags$th(arm, scope = "row"), lapply(fit$risk[[arm]], tags$td))
    })))
  div(class = "risk-wrap", table)
}

blank_cohort <- function(data) {
  validate(need(nrow(data) > 0, "No records match the current selections."))
  data
}
