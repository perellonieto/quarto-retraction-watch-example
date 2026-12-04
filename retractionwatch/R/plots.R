# TODO: Change functions to return plots instead of plotting, to allow choosing between ggplot and plotly

#' Plot retraction rates per year by country class and scenario
#'
#' @param retraction_rates Output of [compute_retraction_rates()].
#' @param year_limits Range of publication years shown.
#' @param create_subplots If `TRUE` (default), one panel per scenario. If
#'   `FALSE`, all the scenarios share a single panel: the colour shows the
#'   country class and the line type the scenario.
#' @param scenarios Character vector of the scenarios to plot, in the order
#'   used for the panels or line types. `NULL` (default) plots every scenario
#'   in `retraction_rates`.
#' @param column Column of `retraction_rates` to plot on the y axis, e.g.
#'   `"retraction_rate_per_100k"` (default), `"retraction_percentage"`,
#'   `"retraction_rate"` or `"retractions"`.
#' @return A ggplot object.
#' @export
plot_retraction_rates <- function(retraction_rates,
                                  year_limits = c(2000, 2023),
                                  create_subplots = TRUE,
                                  scenarios = NULL,
                                  column = "retraction_rate_per_100k") {
  if (!is.character(column) || length(column) != 1 ||
      !column %in% names(retraction_rates)) {
    stop("`column` must be one of the columns of `retraction_rates`: ",
         paste(names(retraction_rates), collapse = ", "))
  }
  y_label <- switch(column,
    retraction_rate_per_100k = "Retractions per 100,000 papers",
    retraction_percentage = "Percentage of Papers Retracted (%)",
    retraction_rate = "Retraction rate (fraction of papers)",
    retractions = "Retractions",
    total_papers = "Papers",
    column
  )
  if (is.null(scenarios)) {
    scenarios <- if (is.factor(retraction_rates$scenario)) {
      levels(droplevels(retraction_rates$scenario))
    } else {
      unique(retraction_rates$scenario)
    }
  } else {
    scenarios <- unique(as.character(unlist(scenarios)))
    unknown <- setdiff(scenarios, retraction_rates$scenario)
    if (length(unknown) > 0) {
      stop("Unknown scenario: ", paste(unknown, collapse = ", "),
           ". Available scenarios: ",
           paste(unique(retraction_rates$scenario), collapse = ", "))
    }
  }
  retraction_rates <- retraction_rates[retraction_rates$scenario %in% scenarios, ]
  retraction_rates$scenario <- factor(retraction_rates$scenario, levels = scenarios)

  if (nrow(retraction_rates) == 0) {
    return(empty_plot("No retraction rates to plot"))
  }

  if (create_subplots) {
    mapping <- aes(publication_year, .data[[column]],
                   colour = country_class)
    panels <- facet_wrap(~scenario, ncol = 2)
  } else {
    mapping <- aes(publication_year, .data[[column]],
                   colour = country_class, linetype = scenario)
    panels <- NULL
  }

  ggplot(retraction_rates, mapping) +
    geom_line() +
    panels +
    scale_x_continuous(
      limits = year_limits,
      breaks = seq(year_limits[1], year_limits[2], by = 5)
    ) +
    labs(y = y_label, x = "Year", colour = NULL, linetype = NULL) +
    theme_bw()
}

#' Autorange every axis of a plotly figure
#'
#' [plotly::ggplotly()] creates one axis per facet row/column (`xaxis`,
#' `xaxis2`, `yaxis`, `yaxis2`, ...), so `layout(xaxis = ..., yaxis = ...)`
#' only affects the first ones. This sets `autorange` on all of them, so
#' every subplot rescales when traces are toggled in the legend. It also
#' merges the legend entries that ggplotly() repeats for every facet, see
#' [merge_facet_legends()].
#'
#' @param widget A plotly figure, e.g. the output of [plotly::ggplotly()].
#' @return The plotly figure with every axis autoranged and one legend entry
#'   per group.
#' @export
autorange_axes <- function(widget) {
  widget <- merge_facet_legends(widget)
  axes <- grep("^[xy]axis[0-9]*$", names(widget$x$layout), value = TRUE)
  for (axis in axes) {
    widget$x$layout[[axis]]$autorange <- TRUE
  }
  widget
}

#' Split a ggplotly() legend into a colour legend and a line type legend
#'
#' When a ggplot maps both `colour` and `linetype`, [plotly::ggplotly()]
#' shows a single legend with one entry per combination, named like
#' `"(United Kingdom,All)"`. This replaces it with two legends: one with a
#' solid line per colour group (e.g. country class) and another with a black
#' line per line type group (e.g. scenario). Clicking a colour entry shows or
#' hides all the lines of that group; the line type entries only describe the
#' line styles.
#'
#' @param widget A plotly figure, e.g. the output of [plotly::ggplotly()] on
#'   a plot that maps `colour` and `linetype`.
#' @param colour_title,linetype_title Titles of the two legends.
#' @return The plotly figure with the two legends.
#' @export
split_colour_linetype_legend <- function(widget, colour_title = NULL,
                                         linetype_title = NULL) {
  widget <- plotly::plotly_build(widget)
  traces <- widget$x$data
  colours <- list()
  dashes <- list()
  first_axes <- NULL

  for (i in seq_along(traces)) {
    name <- traces[[i]]$name
    if (is.null(name)) next
    parts <- regmatches(name, regexec("^\\(([^,]*),(.*)\\)$", name))[[1]]
    if (length(parts) != 3) next
    colour_group <- parts[2]
    linetype_group <- sub(",[0-9]+$", "", parts[3])  # drop a facet suffix
    if (is.null(colours[[colour_group]])) {
      colours[[colour_group]] <- traces[[i]]$line$color
    }
    if (is.null(dashes[[linetype_group]])) {
      dashes[[linetype_group]] <- traces[[i]]$line$dash
    }
    if (is.null(first_axes)) {
      first_axes <- c(traces[[i]]$xaxis %||% "x", traces[[i]]$yaxis %||% "y")
    }
    traces[[i]]$name <- paste0(colour_group, ", ", linetype_group)
    traces[[i]]$legendgroup <- colour_group
    traces[[i]]$showlegend <- FALSE
  }
  if (length(colours) == 0) return(widget)

  # Legend-only traces: no data, so they draw nothing in the panel
  legend_trace <- function(name, colour, dash, legend, group) {
    list(type = "scatter", mode = "lines", x = list(NULL), y = list(NULL),
         name = name, legend = legend, legendgroup = group, showlegend = TRUE,
         hoverinfo = "skip", line = list(color = colour, dash = dash),
         xaxis = first_axes[1], yaxis = first_axes[2])
  }
  colour_traces <- lapply(names(colours), function(g) {
    legend_trace(g, colours[[g]], "solid", "legend", g)
  })
  linetype_traces <- lapply(names(dashes), function(g) {
    legend_trace(g, "black", dashes[[g]], "legend2", paste0("linetype: ", g))
  })
  widget$x$data <- c(traces, colour_traces, linetype_traces)

  # Colour legend at the top right, line type legend below it
  legend <- widget$x$layout$legend %||% list()
  legend$x <- 1.02
  legend$xanchor <- "left"
  legend$y <- 1
  legend$yanchor <- "top"
  legend$title <- list(text = colour_title %||% "")
  legend2 <- legend
  legend2$y <- max(0, 1 - 0.08 * (length(colours) + 1.5))
  legend2$title <- list(text = linetype_title %||% "")
  widget$x$layout$legend <- legend
  widget$x$layout$legend2 <- legend2
  widget$x$layout$showlegend <- TRUE
  widget
}

#' Merge the legend entries that ggplotly() repeats for every facet
#'
#' With ggplot2 4 and [plotly::ggplotly()], a faceted plot gets one legend
#' entry per group and panel, named like `"(United Kingdom,1)"`,
#' `"(United Kingdom,2)"`, ..., so a plot with 4 panels and 3 groups has 12
#' entries. This renames every trace to its group (`"United Kingdom"`), puts
#' all the traces of a group in the same legend group, so that clicking the
#' entry shows or hides the group in every panel, and shows each group once
#' in the legend.
#'
#' @param widget A plotly figure, e.g. the output of [plotly::ggplotly()].
#' @return The plotly figure with one legend entry per group.
#' @export
merge_facet_legends <- function(widget) {
  widget <- plotly::plotly_build(widget)
  names <- vapply(widget$x$data, function(trace) {
    if (is.character(trace$name) && length(trace$name) == 1) trace$name else NA_character_
  }, character(1))
  per_panel <- grepl("^\\(.*,[0-9]+\\)$", names)
  groups <- sub("^\\((.*),[0-9]+\\)$", "\\1", names)
  # Only names repeated with different panel numbers are merged, so that
  # other names in parentheses are left alone
  repeated <- groups[per_panel][duplicated(groups[per_panel])]
  merged <- which(per_panel & groups %in% repeated)
  # The legend entry of each group comes from a line or point trace rather
  # than from a filled band (e.g. a confidence ribbon), so that its key shows
  # the line colour
  filled <- vapply(widget$x$data, function(trace) {
    !is.null(trace$fill) && !identical(trace$fill, "none")
  }, logical(1))
  for (group in unique(groups[merged])) {
    in_group <- merged[groups[merged] == group]
    candidates <- c(in_group[!filled[in_group]], in_group[filled[in_group]])
    for (i in in_group) {
      widget$x$data[[i]]$name <- group
      widget$x$data[[i]]$legendgroup <- group
      widget$x$data[[i]]$showlegend <- i == candidates[1]
    }
  }

  # Bands left out of the legend (e.g. with guides(fill = "none")) have no
  # name: they join the legend group of the line with their colour, so that
  # clicking a legend entry also shows or hides its bands
  rgb <- function(colour) {
    if (!is.character(colour) || length(colour) != 1) return(NA_character_)
    numbers <- regmatches(colour, gregexpr("[0-9.]+", colour))[[1]]
    if (length(numbers) < 3) NA_character_ else paste(numbers[1:3], collapse = ",")
  }
  line_groups <- list()
  for (trace in widget$x$data) {
    if (!is.null(trace$legendgroup) && nzchar(trace$legendgroup)) {
      key <- rgb(trace$line$color)
      if (!is.na(key)) line_groups[[key]] <- trace$legendgroup
    }
  }
  for (i in which(filled)) {
    trace <- widget$x$data[[i]]
    if (is.null(trace$legendgroup) || !nzchar(trace$legendgroup)) {
      group <- line_groups[[rgb(trace$fillcolor)]]
      if (!is.null(group) && !is.na(rgb(trace$fillcolor))) {
        widget$x$data[[i]]$legendgroup <- group
        widget$x$data[[i]]$name <- group
        widget$x$data[[i]]$showlegend <- FALSE
      }
    }
  }
  widget
}

#' Convert a ggplot to plotly keeping the panel heights of `space = "free_y"`
#'
#' [plotly::ggplotly()] ignores `facet_grid(space = "free_y")` and gives every
#' row of panels the same height, so a panel with few categories takes as
#' much space as one with many. This function resizes each row of panels in
#' proportion to its y range, as ggplot2 does, keeping the gaps between rows,
#' and moves the facet strips (labels and boxes on the right) with them.
#'
#' @param p A ggplot object faceted by rows with [ggplot2::facet_grid()].
#' @param ... Passed to [plotly::ggplotly()] (e.g. `height`).
#' @return A plotly object.
#' @export
ggplotly_free_space <- function(p, ...) {
  widget <- plotly::plotly_build(plotly::ggplotly(p, ...))
  built <- ggplot2::ggplot_build(p)
  panel_heights <- vapply(built$layout$panel_params,
                          function(params) diff(params$y.range), numeric(1))
  row_heights <- tapply(panel_heights, built$layout$layout$ROW, max)

  layout <- widget$x$layout
  y_axes <- paste0("yaxis", c("", seq_along(row_heights)[-1]))
  if (!all(y_axes %in% names(layout)) ||
      length(grep("^yaxis[0-9]*$", names(layout))) != length(row_heights)) {
    stop("Expected one plotly y axis per row of panels (facet_grid by rows).")
  }

  # Old domains, from the top row to the bottom one
  old <- lapply(y_axes, function(axis) layout[[axis]]$domain)
  gaps <- vapply(seq_along(old)[-1],
                 function(i) old[[i - 1]][1] - old[[i]][2], numeric(1))
  available <- old[[1]][2] - old[[length(old)]][1] - sum(gaps)
  heights <- available * row_heights / sum(row_heights)
  top <- old[[1]][2]
  new <- vector("list", length(old))
  for (i in seq_along(old)) {
    new[[i]] <- c(top - heights[[i]], top)
    top <- top - heights[[i]] - if (i < length(old)) gaps[[i]] else 0
  }
  # Avoid floating point drift at the bottom edge
  new[[length(new)]][1] <- old[[length(old)]][1]

  # Maps a y position (in paper units) inside an old domain to the new one
  rescale_y <- function(y) {
    for (i in seq_along(old)) {
      if (y >= old[[i]][1] - 1e-9 && y <= old[[i]][2] + 1e-9) {
        return(new[[i]][1] + (y - old[[i]][1]) / diff(old[[i]]) * diff(new[[i]]))
      }
    }
    y
  }

  for (i in seq_along(y_axes)) {
    widget$x$layout[[y_axes[i]]]$domain <- new[[i]]
  }
  # Facet strips: labels at the right edge (x = 1) and their boxes, whose
  # vertical extent is the domain of their row
  widget$x$layout$annotations <- lapply(layout$annotations, function(a) {
    if (identical(a$yref, "paper") && identical(a$xref, "paper") && a$x >= 1) {
      a$y <- rescale_y(a$y)
    }
    a
  })
  widget$x$layout$shapes <- lapply(layout$shapes, function(s) {
    if (identical(s$yref, "paper")) {
      s$y0 <- rescale_y(s$y0)
      s$y1 <- rescale_y(s$y1)
    }
    s
  })
  widget
}

#' Scatter plot of reason counts in two groups coloured by significance
#'
#' Shows a dashed boundary below which reasons are considered low count and,
#' for each period, the line of the expected count ratio.
#'
#' @param results Output of [flag_low_counts()].
#' @param ratios Output of [group_count_ratios()].
#' @inheritParams flag_low_counts
#' @param boundary_period Period whose ratio defines the low-count boundary.
#' @return A ggplot object.
#' @export
plot_reason_counts_scatter <- function(results, ratios,
                                       group_a = "United Kingdom",
                                       group_b = "Other OECD",
                                       threshold = 500, alpha = 0.05,
                                       boundary_period = grep("^Pre-", names(ratios), value = TRUE)[1]) {
  count_a <- paste0("count_", group_a)
  count_b <- paste0("count_", group_b)

  plot_df <- results %>%
    mutate(
      sig_class = case_when(
        p_adj_filtered < alpha & !low_count ~ "Significant (adequate count)",
        p_adj < alpha & low_count ~ "Significant (low count)",
        TRUE ~ "Not significant"
      )
    )

  boundary <- tibble(
    x = c(0, threshold),
    y = (threshold - x) / ratios[[boundary_period]]
  ) %>%
    filter(y >= 0)

  max_x <- max(plot_df[[count_b]])
  mean_lines <- bind_rows(lapply(names(ratios), function(p) {
    tibble(x = c(0, max_x), y = x / ratios[[p]], label = p)
  }))
  line_labels <- mean_lines %>% group_by(label) %>% slice_tail(n = 1) %>% ungroup()

  ggplot(
    plot_df,
    aes(x = .data[[count_b]], y = .data[[count_a]], colour = sig_class, shape = period)
  ) +
    geom_line(data = boundary, aes(x = x, y = y), inherit.aes = FALSE,
              linetype = "dashed") +
    geom_line(data = mean_lines, aes(x = x, y = y, group = label),
              inherit.aes = FALSE) +
    geom_text(data = line_labels, aes(x = x, y = y, label = label),
              inherit.aes = FALSE, hjust = 1, vjust = -1) +
    # `text` is ignored by ggplot2 but shown in the ggplotly() hover text
    suppressWarnings(geom_point(aes(text = paste("flag:", .data$flag)), alpha = 0.7)) +
    scale_colour_manual(values = c("grey70", "red", "orange")) +
    labs(
      x = paste0("Count (", group_b, ")"),
      y = paste0("Count (", group_a, ")"),
      colour = paste0("FDR < ", alpha)
    ) +
    coord_cartesian(xlim = c(0, NA), ylim = c(0, NA)) +
    theme_minimal()
}

#' Dumbbell plot of the proportions of significant reasons in two groups
#'
#' @param sig_long Output of [significant_reasons_long()].
#' @return A ggplot object.
#' @export
plot_significant_reasons <- function(sig_long) {
  ggplot(sig_long, aes(proportion, flag)) +
    geom_line(aes(group = interaction(period, flag)), colour = "grey80") +
    geom_point(aes(colour = group), size = 3) +
    facet_grid(period ~ ., scales = "free_y", space = "free_y") +
    scale_y_reordered()
}

#' Plot one value per country for one scenario, highlighting the UK
#'
#' @param dat Output of [compute_ai_rates_by_country()].
#' @param scenario_name Scenario to plot. If several are given, the countries
#'   are ordered within each scenario and the plot has no title, ready to be
#'   faceted by `scenario` (as done by [plot_all_scenarios()]).
#' @param x Column to plot on the x axis. If the columns `<x>_lower` and
#'   `<x>_upper` exist they are drawn as confidence intervals. Rows where
#'   `x` is `NA` are dropped.
#' @param xlab X axis label.
#' @param label_size Size of the country labels, in mm (ggplot2 units).
#' @param label_gap Number of spaces between each point (or the end of its
#'   interval) and its label.
#' @param sigma Scale of the pseudo-log x axis: linear below `sigma` and
#'   logarithmic above, so that zeros can be shown. Defaults to the smallest
#'   positive value of `x` in `dat`, so all scenarios share the same axis.
#' @return A ggplot object.
#' @export
plot_scenario <- function(dat, scenario_name,
                          x = "ai_retraction_rate_per_100k",
                          xlab = "AI retractions per 100,000 papers (pseudo-log scale, 95% CI)",
                          label_size = 2.5,
                          label_gap = 2,
                          sigma = default_sigma(dat[[x]])) {
  several <- length(scenario_name) > 1
  lower <- paste0(x, "_lower")
  upper <- paste0(x, "_upper")
  has_ci <- all(c(lower, upper) %in% names(dat))
  plot_dat <- dat %>%
    filter(scenario %in% scenario_name, !is.na(.data[[x]])) %>%
    arrange(.data[[x]]) %>%
    mutate(is_uk = Country == "United Kingdom",
           # Labels start after the interval, so they do not cover it
           label_x = if (has_ci) pmax(.data[[x]], .data[[upper]], na.rm = TRUE) else .data[[x]],
           # Non-breaking spaces keep a gap between the point and its label
           # (plotly collapses normal spaces and ignores nudges in pixels)
           label = paste0(strrep("\u00a0", label_gap), Country),
           Country = if (several) {
             reorder_within(Country, .data[[x]], scenario)
           } else {
             factor(Country, levels = Country)
           })

  uk_dat <- filter(plot_dat, is_uk)
  non_uk_dat <- filter(plot_dat, !is_uk)

  p <- ggplot(plot_dat, aes(x = .data[[x]], y = Country))
  if (has_ci) {
    p <- p +
      geom_segment(aes(x = .data[[lower]], xend = .data[[upper]], yend = Country),
                   colour = "grey75", linewidth = 0.4)
    # ggplotly() fails on a segment layer without rows, e.g. when the UK is
    # not among the countries plotted
    if (nrow(uk_dat) > 0) {
      p <- p +
        geom_segment(data = uk_dat,
                     aes(x = .data[[lower]], xend = .data[[upper]], yend = Country),
                     colour = "red", alpha = 0.5, linewidth = 0.4)
    }
  }
  p +
    geom_point(colour = "grey40", size = 1) +
    geom_point(data = uk_dat, colour = "red", size = 1) +
    geom_text(data = non_uk_dat, aes(x = label_x, label = label), colour = "grey40",
              hjust = 0, vjust = 0.5, size = label_size) +
    geom_text(data = uk_dat, aes(x = label_x, label = label), colour = "red",
              hjust = 0, vjust = 0.5, fontface = "bold", size = label_size) +
    scale_x_continuous(trans = scales::pseudo_log_trans(sigma = sigma, base = 10),
                       breaks = pseudo_log_breaks(sigma),
                       labels = scales::label_number(drop0trailing = TRUE, big.mark = ","),
                       expand = expansion(mult = c(0.02, 0.2))) +
    labs(title = if (!several) scenario_name, x = xlab, y = NULL) +
    theme_minimal() +
    theme(axis.text.y = element_blank(), axis.ticks.y = element_blank())
}

# Smallest positive value, used as the linear range of the pseudo-log axis
default_sigma <- function(values) {
  positive <- values[!is.na(values) & values > 0]
  if (length(positive) == 0) 1 else min(positive)
}

# Zero plus the powers of ten from about sigma upwards
pseudo_log_breaks <- function(sigma) {
  function(limits) {
    powers <- 10^seq(floor(log10(sigma)), ceiling(log10(max(limits[2], sigma))))
    c(0, powers[powers >= sigma / 2 & powers <= limits[2]])
  }
}

#' Height in pixels needed so that the country labels do not overlap
#'
#' Each country takes one unit on the y axis, so the height is the number of
#' countries times the height of a line of text, plus the plot margins.
#'
#' @param n_countries Number of countries (rows) in the plot.
#' @param label_size Size of the labels, in mm (ggplot2 units).
#' @param line_spacing Line height relative to the font size.
#' @param margins Pixels taken by the title, x axis and margins.
#' @param min_height Minimum height in pixels.
#' @return The height in pixels.
#' @export
scenario_plot_height <- function(n_countries, label_size = 2.5,
                                 line_spacing = 1.3, margins = 110,
                                 min_height = 300) {
  font_px <- label_size * .pt * 96 / 72
  # The discrete y axis adds 0.6 units of padding on each side
  max(min_height, ceiling((n_countries + 0.2) * font_px * line_spacing + margins))
}

#' Plot every scenario with [plot_scenario()]
#'
#' @inheritParams plot_scenario
#' @param ... Passed to [plot_scenario()].
#' @param interactive If `TRUE`, each plot is converted with
#'   [plotly::ggplotly()] using a height from [scenario_plot_height()], and
#'   the plots are returned as an [htmltools::tagList()] that renders
#'   directly in Quarto/R Markdown.
#' @param ncol If not `NULL`, combine all the scenarios into one figure with
#'   this number of columns: a ggplot faceted by scenario or, when
#'   `interactive = TRUE`, a [plotly::subplot()] where each row is as tall as
#'   its tallest scenario.
#' @return A named list of ggplot objects, one per scenario, or a tagList of
#'   plotly widgets when `interactive = TRUE`. With `ncol`, a single ggplot or
#'   plotly figure. Scenarios where `x` is always `NA` (e.g. the rate in
#'   domestic-only scenarios) are left out.
#' @export
plot_all_scenarios <- function(dat, x = "ai_retraction_rate_per_100k", ...,
                               label_size = 2.5, interactive = FALSE,
                               ncol = NULL) {
  scenarios <- unique(dat$scenario[!is.na(dat[[x]])])
  if (!interactive && !is.null(ncol)) {
    return(plot_scenario(dat, scenarios, x = x, ..., label_size = label_size) +
             facet_wrap(~scenario, ncol = ncol, scales = "free_y"))
  }
  plots <- stats::setNames(
    lapply(scenarios, function(s) plot_scenario(dat, s, x = x, ..., label_size = label_size)),
    scenarios
  )
  if (!interactive) {
    return(plots)
  }
  heights <- vapply(plots, function(p) scenario_plot_height(nrow(p$data), label_size),
                    numeric(1))
  widgets <- Map(function(p, height) {
    widget <- plotly::ggplotly(p, height = height)
    # ggplotly() ignores hjust/vjust in geom_text, so place the labels to
    # the right of the points explicitly
    plotly::style(widget, textposition = "middle right")
  }, plots, heights)
  if (is.null(ncol)) {
    return(do.call(htmltools::tagList, unname(widgets)))
  }

  # subplot() keeps a single title, so show each one as an annotation, which
  # subplot() moves to the top of its panel
  widgets <- Map(function(widget, title) {
    widget <- plotly::plotly_build(widget)
    widget$x$layout$title <- NULL
    widget$x$layout$annotations <- c(widget$x$layout$annotations, list(list(
      text = title, x = 0.5, y = 1, xref = "paper", yref = "paper",
      xanchor = "center", yanchor = "bottom", showarrow = FALSE,
      font = list(size = 14)
    )))
    widget
  }, widgets, names(widgets))
  # Lay out each row in pixels: a band for the title, the panel and a band for
  # the x axis ticks and title. subplot() takes fractions of the plotting area
  # (the figure without its outer margins) and removes the top and bottom
  # margins only between rows, so the bands of the first and last rows go in
  # the outer margins instead
  title_px <- 30
  axis_px <- 60
  outer_margin <- list(t = title_px, b = axis_px)
  panel_px <- vapply(plots, function(p) {
    scenario_plot_height(nrow(p$data), label_size, margins = 0, min_height = 150)
  }, numeric(1))
  row_px <- as.vector(tapply(panel_px, (seq_along(panel_px) - 1) %/% ncol, max)) +
    title_px + axis_px
  row_px[1] <- row_px[1] - title_px
  row_px[length(row_px)] <- row_px[length(row_px)] - axis_px
  area_px <- sum(row_px)
  fig <- plotly::subplot(unname(widgets), nrows = length(row_px),
                         heights = row_px / area_px,
                         margin = c(0.02, 0.02, title_px / area_px, axis_px / area_px),
                         titleX = TRUE)
  fig <- plotly::layout(fig, margin = outer_margin)
  # subplot() copies layout.height from the first widget, which plotly.js
  # uses over the widget height, so set both
  fig$height <- area_px + outer_margin$t + outer_margin$b
  fig$x$layout$height <- fig$height
  fig
}

#' Plot a yearly AI retraction measure by country class and scenario
#'
#' @param data Output of [compute_ai_counts_ts()] or
#'   [compute_ai_proportion_ts()].
#' @param y Column to plot on the y axis. If the columns `<y>_lower` and
#'   `<y>_upper` exist they are drawn as confidence bands.
#' @param ylab Y axis label.
#' @param year_limits Range of publication years shown.
#' @param labels Labels of the y axis breaks, e.g. [scales::label_percent()]
#'   for proportions.
#' @param scenario Optional scenario(s) to plot, e.g.
#'   `"All without mass retractions"` (see [default_scenarios()]). All
#'   scenarios if `NULL`, one panel each. With a single scenario there is one
#'   panel, titled with the scenario.
#' @return A ggplot object, with a pseudo-log y axis (see [plot_scenario()])
#'   so that zeros are shown.
#' @export
plot_ai_ts <- function(data, y = "ai_retractions",
                       ylab = "AI Retractions (counts)",
                       year_limits = c(2000, 2025),
                       labels = scales::label_number(drop0trailing = TRUE, big.mark = ","),
                       scenario = NULL) {
  if (!is.null(scenario)) {
    unknown <- setdiff(scenario, data$scenario)
    if (length(unknown) > 0) {
      stop("Unknown scenario: ", paste(unknown, collapse = ", "),
           ". Available scenarios: ", paste(unique(data$scenario), collapse = ", "))
    }
    data <- data[data$scenario %in% scenario, ]
  }
  data <- filter(data, publication_year >= year_limits[1],
                 publication_year <= year_limits[2])
  sigma <- default_sigma(data[[y]])
  lower <- paste0(y, "_lower")
  upper <- paste0(y, "_upper")

  # The bands are drawn after the lines, as ggplotly() builds the legend from
  # the first layer and the legend should show the lines
  bands <- if (all(c(lower, upper) %in% names(data))) {
    geom_ribbon(aes(ymin = .data[[lower]], ymax = .data[[upper]],
                    fill = country_class),
                colour = NA, alpha = 0.15)
  }
  # One panel per scenario, or a single panel titled with its scenario
  panels <- if (length(scenario) == 1) {
    labs(title = scenario)
  } else {
    facet_wrap(~scenario, ncol = 2)
  }
  ggplot(data, aes(publication_year, .data[[y]], colour = country_class)) +
    geom_line() +
    geom_point() +
    bands +
    panels +
    scale_x_continuous(
      limits = year_limits,
      breaks = seq(year_limits[1], year_limits[2], by = 5)
    ) +
    scale_y_continuous(trans = scales::pseudo_log_trans(sigma = sigma, base = 10),
                       breaks = pseudo_log_breaks(sigma), labels = labels) +
    # The bands have no legend of their own: with both colour and fill in the
    # legend, ggplotly() names the entries "(Other OECD,1)" instead of
    # "Other OECD"
    guides(fill = "none") +
    labs(y = ylab, x = "Year", colour = NULL, fill = NULL) +
    theme_bw()
}

#' Plot the yearly proportion of selected reasons for several groups
#'
#' One panel per group, stacked vertically with a shared y axis and the
#' same colour for each reason in every panel, so the groups can be compared
#' directly. Proportions are computed as in [compute_top_reasons_over_time()].
#'
#' @param data_list Named list of retraction data, one per group (e.g.
#'   `list("United Kingdom" = uk, "Other OECD" = oecd)`). The names are the
#'   panel titles.
#' @param reasons_list Character vector of reasons to plot.
#' @param min_retractions_per_year Years with fewer retractions are dropped.
#'   Either one value or one per group.
#' @inheritParams compute_top_reasons_over_time
#' @return A ggplot object.
#' @export
plot_reasons_over_time_by_group <- function(data_list, reasons_list,
                                            year_col = "publication_year",
                                            min_retractions_per_year = 0,
                                            year_limits = NULL) {
  min_retractions_per_year <- rep_len(min_retractions_per_year, length(data_list))
  proportions <- bind_rows(Map(function(data, min_per_year) {
    compute_top_reasons_over_time(data, n_top = NULL, year_col = year_col,
                                  min_retractions_per_year = min_per_year,
                                  year_limits = year_limits,
                                  reasons_list = reasons_list)
  }, data_list, min_retractions_per_year), .id = "group") %>%
    mutate(group = factor(group, levels = names(data_list)),
           Reason = factor(Reason, levels = reasons_list))

  ggplot(proportions, aes(year, proportion, colour = Reason)) +
    geom_line() +
    geom_point(size = 1) +
    facet_wrap(~group, ncol = 1) +
    scale_y_continuous(labels = scales::label_percent()) +
    labs(x = "Year", y = "Proportion of retractions citing the reason",
         colour = NULL) +
    theme_bw()
}

#' Plot the evolution of the top retraction reasons over time
#'
#' One line per reason ranked in the top `n_top` of at least one year (every
#' reason if `n_top = NULL`), restricted to `reasons_list` if given, showing
#' the proportion of all that year's retractions citing the reason.
#'
#' @inheritParams compute_top_reasons_over_time
#' @return A ggplot object.
#' @export
plot_retraction_reasons_over_time <- function(retraction_data,
                                              n_top = 3,
                                              year_col = "publication_year",
                                              min_retractions_per_year = 100,
                                              year_limits = NULL,
                                              exclude_reasons = NULL,
                                              reasons_list = NULL,
                                              exclude_mass_retractions = FALSE) {
  title <- if (!is.null(n_top)) {
    paste0("Top ", n_top, " retraction reasons of each year")
  } else if (!is.null(reasons_list)) {
    "Selected retraction reasons"
  } else {
    "All retraction reasons"
  }

  if (exclude_mass_retractions) {
    title <- paste(title, "(no mass retractions)")
    retraction_data <- retraction_data[retraction_data$Mass_Retraction == "Other", ]
  }

  proportions <- compute_top_reasons_over_time(
    retraction_data,
    n_top = n_top,
    min_retractions_per_year = min_retractions_per_year,
    year_col = year_col,
    year_limits = year_limits,
    exclude_reasons = exclude_reasons,
    reasons_list = reasons_list
  )
  if (nrow(proportions) == 0) {
    return(empty_plot("No reasons or years to show", title))
  }

  proportions %>%
    ggplot(aes(year, proportion, colour = Reason)) +
    geom_line() +
    geom_point(size = 1) +
    scale_y_continuous(labels = scales::label_percent()) +
    labs(
      x = "Year",
      y = "Proportion of retractions citing the reason",
      colour = NULL,
      title = title
    ) +
    theme_bw()
}

#' Plot the difference in the yearly proportions of retraction reasons
#'
#' For each reason in `reasons_list`, plots the proportion of `data_a`
#' retractions citing the reason minus the proportion of `data_b`
#' retractions citing it, year by year. Proportions are computed with
#' [compute_top_reasons_over_time()], so they are relative to all the
#' retractions of the year in each dataset. Positive values mean the reason
#' is cited more often in `data_a`. Only years present in both datasets are
#' shown.
#'
#' With `show_separated = TRUE`, the two proportions are plotted instead of
#' their difference: one colour per reason, with a solid line for `data_a`
#' and a dotted line for `data_b`.
#'
#' With `create_subplots = TRUE`, each reason gets its own panel, one per
#' row. The panels share the x axis (labelled only in the bottom panel) and
#' the y axis title, and each has its own y range, so that rare reasons are
#' readable too. Each reason keeps the colour it has with
#' `create_subplots = FALSE`, and as the panel titles name the reasons there
#' is no legend (with `show_separated = TRUE`, the title says which line
#' type is each dataset).
#'
#' With `show_confidence_intervals = TRUE`, shaded bands show the confidence
#' interval of each yearly value. Each proportion gets a binomial interval:
#' Wilson's score interval by default, or the exact Clopper-Pearson interval
#' of [binomial_ci()] with `interval_method = "clopper-pearson"`, which is
#' wider. The difference gets Newcombe's interval, which combines the
#' intervals of the two proportions: from `difference - sqrt((proportion_a -
#' lower_a)^2 + (upper_b - proportion_b)^2)` to `difference + sqrt((upper_a -
#' proportion_a)^2 + (proportion_b - lower_b)^2)`. With Wilson intervals
#' this is Newcombe's (1998) method 10, the one usually meant by "Newcombe
#' interval".
#'
#' @param data_a,data_b Two outputs of [load_retraction_data()], or subsets
#'   of it (e.g. one per country group).
#' @param reasons_list Character vector (or list) of the reasons to compare.
#' @param labels Names of the two datasets used in the axis label and title.
#' @param show_separated If `TRUE`, plots the yearly proportion of each
#'   dataset rather than their difference.
#' @param create_subplots If `TRUE`, plots each reason in its own panel, one
#'   per row, with a shared x axis and y axis title.
#' @param reason_labels Where the reason of each panel is written when
#'   `create_subplots = TRUE`: `"top"` (the default) as the panel title, or
#'   `"right"` to the right of the panel, like a legend, wrapped over several
#'   lines to save horizontal space.
#' @param reason_width Maximum number of characters per line of the reasons
#'   with `reason_labels = "right"`.
#' @param show_counts If `TRUE` (requires `create_subplots = TRUE`), writes
#'   above each year's upper confidence bound the papers citing the reason
#'   and all the papers retracted that year (`n/total`), for `data_a` on the
#'   first line and `data_b` on the second, each in its colour from
#'   `group_colours`. The group names in the titles get the same colours
#'   (as HTML, shown by [plotly::ggplotly()]; a static ggplot prints the
#'   tags).
#' @param group_colours Colours of the counts and names of `data_a` and
#'   `data_b` with `show_counts = TRUE`.
#' @param interval_method Interval of each proportion, also used to build
#'   Newcombe's interval of the difference: `"wilson"` (the default, as in
#'   Newcombe's original method) or `"clopper-pearson"` (exact, wider).
#' @param show_confidence_intervals If `TRUE`, draws the confidence interval
#'   of each yearly proportion (or difference) as a shaded band.
#' @param conf_level Confidence level of the intervals.
#' @inheritParams compute_top_reasons_over_time
#' @return A ggplot object. Its data has one row per year and reason with
#'   `n_a`, `total_a`, `proportion_a`, `lower_a`, `upper_a` (and the same
#'   for `_b`), `difference`, `lower` and `upper` or, with
#'   `show_separated = TRUE`, one row per year, reason and dataset with
#'   `group` (from `labels`), `proportion`, `lower` and `upper`.
#' @export
plot_reason_proportion_differences <- function(data_a,
                                               data_b,
                                               reasons_list,
                                               labels = c("Group A", "Group B"),
                                               year_col = "publication_year",
                                               year_limits = NULL,
                                               min_retractions_per_year = 0,
                                               show_separated = FALSE,
                                               create_subplots = FALSE,
                                               reason_labels = c("top", "right"),
                                               reason_width = 20,
                                               show_confidence_intervals = FALSE,
                                               show_counts = FALSE,
                                               group_colours = c("#d7301f", "#2171b5"),
                                               interval_method = c("wilson", "clopper-pearson"),
                                               conf_level = 0.95) {
  interval_method <- match.arg(interval_method)
  interval <- if (interval_method == "wilson") wilson_ci else binomial_ci
  reason_labels <- match.arg(reason_labels)
  if (show_counts && !create_subplots) {
    stop("`show_counts = TRUE` requires `create_subplots = TRUE`.")
  }
  # ggplotly() fails on layers without rows, so an empty selection of reasons
  # or years gives a placeholder instead
  reasons_list <- as.character(unlist(reasons_list))
  if (length(reasons_list) == 0) {
    return(empty_plot("No reasons to show"))
  }
  differences <- yearly_reason_proportion_differences(
    data_a, data_b, reasons_list, year_col, year_limits,
    min_retractions_per_year
  )
  if (nrow(differences) == 0) {
    return(empty_plot("No years with retractions citing these reasons in both groups"))
  }
  differences <- differences %>%
    mutate(
      lower_a = interval(n_a, total_a, conf_level)$lower,
      upper_a = interval(n_a, total_a, conf_level)$upper,
      lower_b = interval(n_b, total_b, conf_level)$lower,
      upper_b = interval(n_b, total_b, conf_level)$upper,
      # Newcombe's interval for a difference of two proportions
      lower = difference - sqrt((proportion_a - lower_a)^2 + (upper_b - proportion_b)^2),
      upper = difference + sqrt((upper_a - proportion_a)^2 + (proportion_b - lower_b)^2)
    )
  # Drawn after the lines, as ggplotly() builds the legend from the first layer
  ci_band <- function() {
    if (show_confidence_intervals) {
      geom_ribbon(aes(ymin = lower, ymax = upper, fill = Reason),
                  alpha = 0.15, colour = NA)
    }
  }

  # With create_subplots, one reason per row, sharing the x axis (labelled
  # only in the bottom panel) and the y axis title, each with its own y range.
  # Each reason keeps the colour it has in the single panel; the panel titles
  # name the reasons, so the legend is left out (ggplotly() would also repeat
  # it for every panel)
  # With show_counts, above each year's highest bound: the papers citing the
  # reason and all the papers retracted that year, in group A (upper line,
  # in group_colours[1]) and group B (lower line, in group_colours[2]). Each
  # line is its own label so it can have its own colour. ggplotly() ignores
  # vjust, so the lines are raised by fractions of each panel's range
  count_labels <- function() {
    if (!show_counts) {
      return(NULL)
    }
    top <- if (show_separated) pmax(differences$upper_a, differences$upper_b) else differences$upper
    bottom <- if (show_separated) pmin(differences$lower_a, differences$lower_b) else differences$lower
    counts <- differences %>%
      mutate(top = top, bottom = bottom) %>%
      group_by(Reason) %>%
      mutate(range = max(top, na.rm = TRUE) - min(bottom, na.rm = TRUE),
             label_y_b = top + 0.10 * range,
             label_y = top + 0.26 * range) %>%
      ungroup()
    list(
      geom_text(data = mutate(counts, label = paste0(n_a, "/", total_a)),
                aes(x = year, y = label_y, label = label),
                inherit.aes = FALSE, size = 2.3, colour = group_colours[1]),
      geom_text(data = mutate(counts, label = paste0(n_b, "/", total_b)),
                aes(x = year, y = label_y_b, label = label),
                inherit.aes = FALSE, size = 2.3, colour = group_colours[2])
    )
  }
  # With show_counts, the group names in the titles are coloured like their
  # counts, so that the titles are the key. The HTML is shown by ggplotly();
  # a static ggplot prints the tags
  group_name <- function(i) {
    if (show_counts) {
      paste0("<span style='color:", group_colours[i], "'>", labels[i], "</span>")
    } else {
      labels[i]
    }
  }
  # The count labels are centred on label_y, so the panels get extra room at
  # the top for their upper line
  y_expand <- if (show_counts) expansion(mult = c(0.05, 0.3)) else waiver()

  subplots <- function() {
    if (!create_subplots) {
      return(NULL)
    }
    if (reason_labels == "top") {
      return(list(facet_wrap(~Reason, ncol = 1, scales = "free_y"),
                  theme(legend.position = "none")))
    }
    # Reasons to the right of each panel, wrapped to `reason_width`
    # characters per line and written horizontally, like a legend. ggplotly()
    # does not leave room for them, so the right margin is widened to fit the
    # longest line
    lines <- unlist(strsplit(stringr::str_wrap(unique(differences$Reason), reason_width), "\n"))
    longest <- max(nchar(lines), 0)
    list(facet_grid(Reason ~ ., scales = "free_y",
                    labeller = label_wrap_gen(width = reason_width)),
         theme(legend.position = "none",
               strip.background = element_blank(),
               strip.text.y = element_text(angle = 0, hjust = 0),
               plot.margin = margin(5.5, 5.5 + 4.5 * longest, 5.5, 5.5)))
  }

  if (show_separated) {
    side <- function(suffix, label) {
      differences %>%
        select(year, Reason, ends_with(suffix)) %>%
        rename_with(~ sub(paste0(suffix, "$"), "", .x), ends_with(suffix)) %>%
        mutate(group = label)
    }
    proportions <- bind_rows(side("_a", labels[1]), side("_b", labels[2])) %>%
      mutate(group = factor(group, levels = labels))
    return(
      ggplot(proportions, aes(year, proportion, colour = Reason, linetype = group,
                              group = interaction(Reason, group))) +
        geom_line() +
        geom_point(size = 1) +
        ci_band() +
        scale_linetype_manual(values = stats::setNames(c("solid", "dotted"), labels)) +
        scale_y_continuous(labels = scales::label_percent(), expand = y_expand) +
        labs(
          x = "Year",
          y = "Proportion of retractions citing the reason",
          colour = NULL,
          fill = NULL,
          linetype = NULL,
          title = paste0("Yearly proportions of retraction reasons:\n",
                         group_name(1), " (solid) vs ", group_name(2), " (dotted)")
        ) +
        theme_bw() +
        count_labels() +
        subplots()
    )
  }

  ggplot(differences, aes(year, difference, colour = Reason)) +
    geom_hline(yintercept = 0, linetype = "dashed", colour = "grey50") +
    geom_line() +
    geom_point(size = 1) +
    ci_band() +
    scale_y_continuous(labels = scales::label_percent(), expand = y_expand) +
    labs(
      x = "Year",
      y = paste0("Proportion difference (", group_name(1), " - ", group_name(2), ")"),
      colour = NULL,
      fill = NULL,
      title = paste0("Difference in yearly proportions of retraction reasons: ",
                     group_name(1), " vs ", group_name(2))
    ) +
    theme_bw() +
    count_labels() +
    subplots()
}

#' Forest plot of the proportions of retraction reasons in two datasets
#'
#' One row per reason in `reasons_list` and dataset: the point is the
#' proportion of the dataset's retracted papers citing the reason over the
#' whole year interval (papers citing it divided by all papers retracted in
#' `year_limits`, each paper counted once), and the whiskers its exact
#' (Clopper-Pearson) binomial confidence interval. Reasons are split and
#' cleaned as in [compute_top_reasons_over_time()] and sorted by their
#' proportion in `data_a`.
#'
#' @inheritParams plot_reason_proportion_differences
#' @param conf_level Confidence level of the intervals.
#' @return A ggplot object. Its data has one row per reason and dataset with
#'   columns `Reason`, `group` (from `labels`), `papers` (papers citing the
#'   reason), `total` (papers retracted in the period), `proportion`,
#'   `lower`, `upper` and `y` (the vertical position of the row).
#' @export
plot_reason_proportions_forest <- function(data_a,
                                           data_b,
                                           reasons_list,
                                           labels = c("Group A", "Group B"),
                                           year_col = "publication_year",
                                           year_limits = NULL,
                                           conf_level = 0.95) {
  reasons_list <- as.character(unlist(reasons_list))
  if (length(reasons_list) == 0) {
    return(empty_plot("No reasons to show"))
  }
  summarise_dataset <- function(data, label) {
    counts <- yearly_reason_counts(data, year_col, min_retractions_per_year = 0,
                                   year_limits, exclude_reasons = NULL)
    citing <- counts$reason_counts %>%
      group_by(Reason) %>%
      summarise(papers = sum(n), .groups = "drop")
    tibble(Reason = reasons_list, group = label,
           total = sum(counts$totals$total)) %>%
      left_join(citing, by = "Reason") %>%
      mutate(papers = coalesce(papers, 0L))
  }
  summary <- bind_rows(summarise_dataset(data_a, labels[1]),
                       summarise_dataset(data_b, labels[2])) %>%
    mutate(group = factor(group, levels = labels),
           proportion = papers / total,
           lower = binomial_ci(papers, total, conf_level)$lower,
           upper = binomial_ci(papers, total, conf_level)$upper)

  # One line per reason, the first dataset just above it and the second just
  # below. Positions are set by hand because ggplotly() does not convert a
  # vertical position_dodge()
  reason_order <- summary %>%
    filter(group == labels[1]) %>%
    arrange(proportion) %>%
    pull(Reason)
  summary <- summary %>%
    mutate(y = match(Reason, reason_order) +
             ifelse(group == labels[1], 0.15, -0.15))
  ci_label <- paste0(round(100 * conf_level), "% CI")

  ggplot(summary, aes(proportion, y, colour = group)) +
    # Points come first because ggplotly() builds the legend from the first
    # layer, and the whiskers would give legend entries without markers.
    # `text` is ignored by ggplot2 but shown in the ggplotly() hover text
    suppressWarnings(geom_point(aes(text = paste0(
      Reason, "<br>", group, ": ", scales::percent(proportion, 0.1),
      " (", ci_label, " ", scales::percent(lower, 0.1), " - ",
      scales::percent(upper, 0.1), ")<br>", scales::comma(papers), " of ",
      scales::comma(total), " retractions"
    )), size = 2.5)) +
    geom_errorbar(aes(xmin = lower, xmax = upper), width = 0.15,
                  orientation = "y") +
    scale_x_continuous(labels = scales::label_percent()) +
    scale_y_continuous(breaks = seq_along(reason_order), labels = reason_order,
                       minor_breaks = NULL) +
    scale_colour_manual(values = stats::setNames(c("#1b9e77", "#d95f02"), labels)) +
    labs(
      x = paste0("Proportion of retractions citing the reason (", ci_label, ")"),
      y = NULL,
      colour = NULL,
      title = paste0("Retraction reasons: ", labels[1], " vs ", labels[2]),
      caption = paste0("Points: proportion over the whole period. Whiskers: exact binomial ",
                       ci_label)
    ) +
    theme_bw() +
    theme(plot.title.position = "plot")
}

#' Plot the average yearly proportion of each reason across groups
#'
#' Summarises the output of [calculate_proportion_of_retractions_per_year()]
#' (one row per country) or
#' [calculate_proportion_of_retractions_per_year_by_publisher()] (one row per
#' publisher): for each year and reason, a line shows the mean proportion
#' across the groups and a band its interquartile range (25th to 75th
#' percentile). Each group counts the same, whatever its number of
#' retractions, and groups without retractions in a year are left out of
#' that year.
#'
#' @param proportions Output of [calculate_proportion_of_retractions_per_year()]
#'   or [calculate_proportion_of_retractions_per_year_by_publisher()].
#' @param group_col Column with the groups: `"Publisher"` or `"Country"`. By
#'   default, whichever of the two is in `proportions`.
#' @param group_label Plural name of the groups used in the title and hover
#'   text. By default `"publishers"` or `"countries"`.
#' @param interactive If `TRUE`, returns a plotly figure in which each band
#'   shares the legend entry of its line, so clicking a reason toggles both.
#' @return A ggplot object, or a plotly object when `interactive = TRUE`. The
#'   ggplot data has one row per year and reason with columns
#'   `mean_proportion`, `q25`, `q75` and `n_groups`.
#' @export
plot_reason_proportions_across_groups_by_year <- function(proportions,
                                                  group_col = NULL,
                                                  group_label = NULL,
                                                  interactive = FALSE,
                                                  title = NULL) {
  if (nrow(proportions) == 0) {
    return(empty_plot("No reasons or years to show", title))
  }
  if (is.null(group_col)) {
    group_col <- intersect(c("Publisher", "Country"), names(proportions))[1]
    if (is.na(group_col)) {
      stop("`proportions` needs a `Publisher` or `Country` column, ",
           "or set `group_col`.")
    }
  }
  if (is.null(group_label)) {
    group_label <- switch(group_col, Publisher = "publishers",
                          Country = "countries", tolower(group_col))
  }

  summary <- proportions %>%
    group_by(year, Reason) %>%
    summarise(mean_proportion = mean(proportion),
              q25 = stats::quantile(proportion, 0.25, names = FALSE),
              q75 = stats::quantile(proportion, 0.75, names = FALSE),
              n_groups = n_distinct(.data[[group_col]]),
              .groups = "drop")

  p <- ggplot(summary, aes(year, mean_proportion, colour = Reason, fill = Reason)) +
    geom_ribbon(aes(ymin = q25, ymax = q75), alpha = 0.15, colour = NA) +
    geom_line() +
    # `text` is ignored by ggplot2 but shown in the ggplotly() hover text
    suppressWarnings(geom_point(aes(text = paste0(
      toupper(substr(group_label, 1, 1)), substring(group_label, 2), ": ",
      n_groups
    )))) +
    scale_y_continuous(labels = scales::label_percent()) +
    labs(
      title = if (is.null(title)) {
        paste("Average proportion of retractions per reason across\n",
              group_label)
      } else {
        title
      },
      x = "Year",
      y = "Mean proportion of retractions (IQR band)",
      colour = "Reason",
      fill = "Reason"
    ) +
    theme_minimal()

  if (!interactive) {
    return(p)
  }

  # ggplotly() adds a legend entry "(Reason,1)" for each band: hide it and
  # group each band with its line, so that clicking a reason toggles both
  widget <- plotly::plotly_build(plotly::ggplotly(p))
  widget$x$data <- lapply(widget$x$data, function(trace) {
    reason <- sub("^\\((.*),1\\)$", "\\1", trace$name)
    trace$legendgroup <- reason
    if (!identical(trace$name, reason)) {
      trace$name <- reason
      trace$showlegend <- FALSE
    }
    trace
  })
  widget
}

#' Bar plot of the number of retractions per year
#'
#' Counts the distinct retracted papers (`Record ID`) of each year, so a
#' paper with authors in several countries counts once.
#'
#' @param retraction_data Output of [load_retraction_data()], or a subset of
#'   it (e.g. without mass retractions).
#' @param year_col Year column to use, `"publication_year"` (the default) or
#'   `"retraction_year"`.
#' @param year_limits Optional length-2 vector with the first and last year
#'   (inclusive).
#' @param title Plot title.
#' @param colour Fill colour of the bars.
#' @return A ggplot object. Its data has columns `year` and `retractions`.
#' @export
plot_number_of_total_retractions_per_year <- function(retraction_data,
                                                      year_col = "publication_year",
                                                      year_limits = NULL,
                                                      title = "Number of retractions per year",
                                                      colour = "#1b9e77") {
  counts <- retraction_data %>%
    distinct(`Record ID`, year = .data[[year_col]]) %>%
    filter(!is.na(year))
  if (!is.null(year_limits)) {
    counts <- counts %>%
      filter(year >= year_limits[1], year <= year_limits[2])
  }
  counts <- count(counts, year, name = "retractions")

  ggplot(counts, aes(year, retractions)) +
    geom_col(fill = colour) +
    scale_y_continuous(labels = scales::label_comma()) +
    labs(
      x = if (year_col == "publication_year") "Publication year" else "Retraction year",
      y = "Number of retractions",
      title = title
    ) +
    theme_minimal()
}

#' Bar plot of the publications and retractions of each country
#'
#' One horizontal bar per country with its number of published documents,
#' and inside it a thinner bar with its number of retracted papers, both on
#' a log scale. Countries are sorted by their number of documents. A paper
#' with authors in several countries counts once for each of them, as in the
#' SCImago counts. The ggplotly() hover text shows both counts and the
#' retractions per 100,000 documents.
#'
#' @param publication_counts Publications per country: either the output of
#'   [publication_counts_by_country()] (columns `Country` and
#'   `total_papers`, already limited to the years wanted) or SCImago counts
#'   (columns `Country`, `Year` and `Documents`, see
#'   [build_sjr_country_counts()]), which are limited to `year_limits`.
#' @param retraction_data Output of [load_retraction_data()], or a subset of
#'   it. Only the countries in `publication_counts` are shown.
#' @param year_limits Optional length-2 vector with the first and last year
#'   (inclusive) of the retractions (and of SCImago counts with a `Year`
#'   column) counted.
#' @param year_col Year column of the retractions used by `year_limits`.
#' @param colour Colour of the bars: lighter for the documents and solid for
#'   the retractions.
#' @param highlight_countries Optional character vector of countries whose
#'   bars are drawn in `highlight_colour` instead of `colour` (e.g.
#'   `"United Kingdom"`). The legend, in grey, only tells the documents
#'   from the retractions, whatever the colour of the bars.
#' @param highlight_colour Colour of the bars of `highlight_countries`.
#' @param show_ratio If `TRUE`, writes the retractions as a percentage of
#'   the documents (`retraction_ratio`, with two significant digits) in
#'   parentheses, e.g. "(0.040%)", to the right of each retractions bar.
#' @param show_counts If `TRUE`, writes the number of documents inside each
#'   documents bar, next to its right end.
#' @param title Plot title.
#' @return A ggplot object. Its data has one row per country with columns
#'   `Country`, `total_papers`, `retractions`, `retraction_ratio`,
#'   `retractions_per_100k`, `highlighted` and `y` (the vertical position of
#'   the bar).
#' @export
plot_publication_counts_and_retractions <- function(publication_counts,
                                                    retraction_data,
                                                    year_limits = NULL,
                                                    year_col = "publication_year",
                                                    colour = "steelblue",
                                                    highlight_countries = NULL,
                                                    highlight_colour = "red",
                                                    show_ratio = FALSE,
                                                    show_counts = FALSE,
                                                    title = "Published documents and retractions per country") {
  if (!"total_papers" %in% names(publication_counts)) {
    require_columns(publication_counts, c("Country", "Year", "Documents"),
                    "plot_publication_counts_and_retractions")
    publication_counts <- publication_counts_by_country(publication_counts, year_limits)
  }
  papers <- retraction_data %>%
    filter(Country %in% publication_counts$Country) %>%
    distinct(`Record ID`, Country, year = .data[[year_col]])
  if (!is.null(year_limits)) {
    papers <- papers %>%
      filter(!is.na(year), year >= year_limits[1], year <= year_limits[2])
  }
  retractions <- count(distinct(papers, `Record ID`, Country), Country,
                       name = "retractions")

  counts <- publication_counts %>%
    select(Country, total_papers) %>%
    left_join(retractions, by = "Country") %>%
    mutate(retractions = coalesce(retractions, 0L),
           retraction_ratio = retractions / total_papers,
           retractions_per_100k = 100000 * retraction_ratio,
           highlighted = Country %in% highlight_countries) %>%
    arrange(total_papers) %>%
    mutate(y = seq_len(n()))
  if (nrow(counts) == 0) {
    return(empty_plot("No countries to show", title))
  }

  hover <- paste0(counts$Country,
                  "<br>Documents: ", scales::comma(counts$total_papers),
                  "<br>Retractions: ", scales::comma(counts$retractions),
                  "<br>Retractions per 100,000 documents: ",
                  formatC(counts$retractions_per_100k, format = "f", digits = 1))
  counts$hover <- hover
  # Ratio labels to the right of the retractions bars, in parentheses as
  # they are percentages, not counts on the x axis. ggplotly() ignores
  # hjust, so the labels are centred at 3.3 times the bar length (a fixed
  # distance on the log scale) rather than left-aligned at its end
  ratio_labels <- function() {
    if (show_ratio) {
      geom_text(data = counts,
                aes(x = 3.3 * pmax(retractions, 1), y = y,
                    # Two significant digits, keeping trailing zeros (0.040%)
                    label = if_else(retraction_ratio == 0, "(0%)",
                                    paste0("(", formatC(100 * retraction_ratio, digits = 2,
                                                        format = "fg", flag = "#"), "%)"))),
                size = 3, hjust = 0.5)
    }
  }
  # Document counts inside the documents bars, ending before their right
  # end. ggplotly() ignores hjust, so each label is centred at the bar end
  # divided by a factor that grows with the label's length: on the log
  # scale, about 0.1 decades per character of half its width plus one of gap
  count_labels <- function() {
    if (show_counts) {
      labels <- scales::comma(counts$total_papers)
      geom_text(data = mutate(counts, label = labels,
                              x = total_papers / 10^(0.1 * (nchar(labels) / 2 + 1))),
                aes(x = x, y = y, label = label),
                size = 3, hjust = 0.5)
    }
  }
  # One layer per kind of bar and colour, with a fixed fill so that the bars
  # are left out of the legend. Bars start at 1, as 0 is not on a log scale.
  # Layers without rows are skipped, as ggplotly() fails on empty layers
  bars <- function(data, xmax, half_height, fill) {
    if (nrow(data) > 0) {
      # `text` is ignored by ggplot2 but shown in the ggplotly() hover text
      suppressWarnings(geom_rect(data = data,
                                 aes(xmin = 1, xmax = .data[[xmax]],
                                     ymin = y - half_height, ymax = y + half_height,
                                     text = hover),
                                 fill = fill))
    }
  }
  # The legend comes from zero-size rectangles mapped to grey keys, so it
  # does not depend on the colours of the bars (blue or highlighted)
  legend_keys <- tibble(key = c("Documents", "Retractions"), y = counts$y[1])
  retracted <- filter(counts, retractions > 0)
  ggplot(counts) +
    geom_rect(data = legend_keys,
              aes(xmin = 1, xmax = 1, ymin = y, ymax = y, fill = key)) +
    bars(filter(counts, !highlighted), "total_papers", 0.4, scales::alpha(colour, 0.35)) +
    bars(filter(counts, highlighted), "total_papers", 0.4, scales::alpha(highlight_colour, 0.35)) +
    # Countries without retractions have no inner bar
    bars(filter(retracted, !highlighted), "retractions", 0.2, colour) +
    bars(filter(retracted, highlighted), "retractions", 0.2, highlight_colour) +
    ratio_labels() +
    count_labels() +
    scale_fill_manual(values = c(Documents = "grey80", Retractions = "grey45")) +
    scale_x_log10(labels = scales::label_comma(),
                  breaks = scales::breaks_log(n = 8)) +
    scale_y_continuous(breaks = counts$y, labels = counts$Country,
                       expand = expansion(add = 0.5)) +
    labs(x = "Count (log scale)", y = NULL, fill = NULL, title = title) +
    theme_minimal() +
    theme(panel.grid.major.y = element_blank(),
          panel.grid.minor.y = element_blank())
}

#' Scatter plot of the number of retractions per year for each publisher
#'
#' Counts the distinct retracted papers (`Record ID`) of each publisher and
#' year and draws one point per publisher and year, coloured by publisher.
#' Papers without a publisher are left out. With thousands of publishers the
#' legend is hidden by default; in [plotly::ggplotly()] the hover text shows
#' the publisher of each point.
#'
#' @inheritParams plot_number_of_total_retractions_per_year
#' @param top_n If not `NULL`, only the `top_n` publishers with the most
#'   retractions over the period (within `year_limits`) are shown.
#' @param show_legend If `TRUE`, shows the legend of publisher colours,
#'   ordered from the most to the least retractions.
#' @param yscale Scale of the y axis: `"linear"` or `"log"` (base 10), which
#'   keeps publishers with few retractions visible next to the largest ones.
#' @param title Plot title.
#' @return A ggplot object. Its data has columns `Publisher` (a factor
#'   ordered from the most to the least retractions), `year` and
#'   `retractions`.
#' @export
plot_number_of_retractions_per_year_per_publisher <- function(retraction_data,
                                                              year_col = "publication_year",
                                                              year_limits = NULL,
                                                              top_n = NULL,
                                                              show_legend = FALSE,
                                                              yscale = c("linear", "log"),
                                                              title = "Number of retractions per year and publisher") {
  yscale <- match.arg(yscale)
  papers <- retraction_data %>%
    distinct(`Record ID`, Publisher, year = .data[[year_col]]) %>%
    filter(!is.na(year), !is.na(Publisher))
  if (!is.null(year_limits)) {
    papers <- papers %>%
      filter(year >= year_limits[1], year <= year_limits[2])
  }

  publisher_order <- papers %>%
    count(Publisher, sort = TRUE) %>%
    pull(Publisher)
  if (!is.null(top_n)) {
    publisher_order <- utils::head(publisher_order, top_n)
  }

  counts <- papers %>%
    filter(Publisher %in% publisher_order) %>%
    count(Publisher, year, name = "retractions") %>%
    mutate(Publisher = factor(Publisher, levels = publisher_order))

  y_scale <- if (yscale == "log") {
    scale_y_log10(labels = scales::label_comma())
  } else {
    scale_y_continuous(labels = scales::label_comma())
  }

  # `text` is ignored by ggplot2 but shown in the ggplotly() hover text
  ggplot(counts, aes(year, retractions, colour = Publisher)) +
    suppressWarnings(geom_point(aes(text = Publisher), alpha = 0.7)) +
    y_scale +
    labs(
      x = if (year_col == "publication_year") "Publication year" else "Retraction year",
      y = if (yscale == "log") "Number of retractions (log scale)" else "Number of retractions",
      colour = "Publisher",
      title = title
    ) +
    theme_minimal() +
    theme(legend.position = if (show_legend) "right" else "none")
}

#' Bar plot of the share of retractions of the top publishers
#'
#' Counts the distinct retracted papers (`Record ID`) of each publisher and
#' shows, as one bar each, the proportion of all retractions of the `top_n`
#' publishers with the most retractions, plus one bar for all the other
#' publishers together. Papers without a publisher are left out. A bar chart
#' is used rather than a pie chart because [plotly::ggplotly()] cannot
#' convert pie charts.
#'
#' @inheritParams plot_number_of_retractions_per_year_per_publisher
#' @param top_n Number of publishers shown separately.
#' @param other_label Label of the bar grouping the remaining publishers.
#' @param colour Fill colour of the publisher bars (the other publishers are
#'   grey).
#' @return A ggplot object. Its data has one row per bar with columns
#'   `Publisher` (a factor in plotting order), `retractions` and
#'   `proportion`.
#' @export
plot_proportion_of_total_retractions_per_publisher <- function(retraction_data,
                                                               top_n = 10,
                                                               year_col = "publication_year",
                                                               year_limits = NULL,
                                                               other_label = "Other publishers",
                                                               colour = "#1b9e77",
                                                               title = "Share of retractions per publisher") {
  papers <- retraction_data %>%
    distinct(`Record ID`, Publisher, year = .data[[year_col]]) %>%
    filter(!is.na(Publisher))
  if (!is.null(year_limits)) {
    papers <- papers %>%
      filter(!is.na(year), year >= year_limits[1], year <= year_limits[2])
  }

  counts <- papers %>%
    count(Publisher, name = "retractions", sort = TRUE)
  top <- utils::head(counts, top_n)
  others <- sum(counts$retractions) - sum(top$retractions)
  if (others > 0) {
    top <- bind_rows(top, tibble(Publisher = other_label, retractions = others))
  }
  shares <- top %>%
    mutate(proportion = retractions / sum(counts$retractions),
           # Largest publisher at the top, other publishers at the bottom
           Publisher = factor(Publisher, levels = rev(Publisher)),
           is_other = Publisher == other_label)

  # `text` is ignored by ggplot2 but shown in the ggplotly() hover text
  ggplot(shares, aes(proportion, Publisher, fill = is_other)) +
    suppressWarnings(geom_col(aes(text = paste0(
      Publisher, "<br>", scales::comma(retractions), " retractions (",
      scales::percent(proportion, accuracy = 0.1), ")"
    )), orientation = "y")) +
    # Labels are centred just right of each bar: ggplotly() ignores hjust, so
    # the gap is part of their x position
    geom_text(aes(x = proportion + 0.05 * max(proportion),
                  label = scales::percent(proportion, accuracy = 0.1)),
              size = 3) +
    scale_x_continuous(labels = scales::label_percent(),
                       expand = expansion(mult = c(0, 0.12))) +
    scale_fill_manual(values = c(`FALSE` = colour, `TRUE` = "grey60"),
                      guide = "none") +
    labs(x = "Proportion of all retractions", y = NULL, title = title) +
    theme_minimal()
}

#' Heatmap of how often retraction reasons are cited in the same paper
#'
#' For every pair of reasons, counts the retracted papers (distinct
#' `Record ID`s) citing both. The diagonal has the number of papers citing
#' each reason. Reasons are split and cleaned as in
#' [compute_top_reasons_over_time()] and sorted from the most cited (top
#' left) to the least cited. Each reason is numbered by this rank: the y axis
#' shows the reason followed by its number and the x axis only the number.
#' The colour scale is logarithmic because pair
#' counts range from one paper to tens of thousands. Pairs never cited
#' together are left blank.
#'
#' With `proportion = TRUE`, each cell shows instead the Jaccard index of the
#' pair: the papers citing both reasons divided by the papers citing either.
#' The diagonal (always 100%) is then left grey, and reasons are sorted (and
#' `top_n` selected) by their highest Jaccard index with any other reason,
#' so the reasons most tied to another one come first. Ties are sorted by
#' the number of papers citing the reason.
#'
#' @param retraction_data Output of [load_retraction_data()].
#' @param year_limits Optional length-2 vector with the first and last year
#'   (inclusive) of the retractions used. All retractions if `NULL`.
#' @param reasons_list Optional character vector (or list) of reasons to
#'   include. All reasons if `NULL`.
#' @param top_n If not `NULL`, only the `top_n` first reasons (among
#'   `reasons_list`, if given) are shown: the most cited ones or, with
#'   `proportion = TRUE`, those with the highest Jaccard index with another
#'   reason.
#' @param proportion If `TRUE`, shows the Jaccard index of each pair instead
#'   of the number of papers.
#' @param year_col Year column used by `year_limits`, `"publication_year"`
#'   (the default) or `"retraction_year"`.
#' @param title Plot title.
#' @return A ggplot object. Its data has one row per pair of reasons cited
#'   together, with columns `reason_a`, `reason_b`, `papers` (papers citing
#'   both), `share` (proportion of the papers citing `reason_a` that also
#'   cite `reason_b`) and `jaccard` (papers citing both divided by papers
#'   citing either).
#' @export
plot_reasons_coocurrence_matrix <- function(retraction_data,
                                            year_limits = NULL,
                                            reasons_list = NULL,
                                            top_n = NULL,
                                            proportion = FALSE,
                                            year_col = "publication_year",
                                            title = "Co-occurrence of retraction reasons in the same paper") {
  papers <- retraction_data %>%
    distinct(`Record ID`, year = .data[[year_col]], Reason)
  if (!is.null(year_limits)) {
    papers <- papers %>%
      filter(!is.na(year), year >= year_limits[1], year <= year_limits[2])
  }
  paper_reasons <- papers %>%
    separate_rows(Reason, sep = ";") %>%
    mutate(Reason = str_trim(Reason)) %>%
    filter(Reason != "") %>%
    distinct(`Record ID`, Reason)
  if (!is.null(reasons_list)) {
    paper_reasons <- paper_reasons %>%
      filter(Reason %in% as.character(unlist(reasons_list)))
  }

  # Every pair of reasons of the same paper, including each reason with itself
  pairs <- inner_join(paper_reasons, paper_reasons, by = "Record ID",
                      suffix = c("_a", "_b"), relationship = "many-to-many") %>%
    count(reason_a = Reason_a, reason_b = Reason_b, name = "papers")
  totals <- filter(pairs, reason_a == reason_b) %>%
    select(reason = reason_a, total = papers)
  pairs <- pairs %>%
    left_join(rename(totals, total_a = total), by = c("reason_a" = "reason")) %>%
    left_join(rename(totals, total_b = total), by = c("reason_b" = "reason")) %>%
    mutate(share = papers / total_a,
           jaccard = papers / (total_a + total_b - papers)) %>%
    select(-total_a, -total_b)

  # Most cited reasons first or, for proportions, those with the highest
  # Jaccard index with another reason
  ranking <- totals
  if (proportion) {
    best_pair <- pairs %>%
      filter(reason_a != reason_b) %>%
      group_by(reason = reason_a) %>%
      summarise(max_jaccard = max(jaccard), .groups = "drop")
    ranking <- ranking %>%
      left_join(best_pair, by = "reason") %>%
      mutate(max_jaccard = coalesce(max_jaccard, 0)) %>%
      arrange(desc(max_jaccard), desc(total), reason)
  } else {
    ranking <- arrange(ranking, desc(total), reason)
  }
  reason_order <- ranking$reason
  if (!is.null(top_n)) {
    reason_order <- utils::head(reason_order, top_n)
  }
  pairs <- pairs %>%
    filter(reason_a %in% reason_order, reason_b %in% reason_order) %>%
    mutate(reason_a = factor(reason_a, levels = rev(reason_order)),
           reason_b = factor(reason_b, levels = reason_order),
           # The diagonal is always 100% for proportions, so it is not coloured
           value = if (proportion) {
             ifelse(reason_a == reason_b, NA_real_, jaccard)
           } else {
             papers
           })

  # Each reason is numbered by its rank: "Reason (1)" on the y axis and only
  # the number on the x axis
  rank <- stats::setNames(seq_along(reason_order), reason_order)
  numbered <- function(reason) paste0(reason, " (", rank[as.character(reason)], ")")

  # `text` is ignored by ggplot2 but shown in the ggplotly() hover text
  fill_scale <- if (proportion) {
    scale_fill_viridis_c(labels = scales::label_percent(), option = "magma",
                         direction = -1, na.value = "grey85")
  } else {
    scale_fill_viridis_c(trans = "log10", labels = scales::label_comma(),
                         option = "magma", direction = -1)
  }

  ggplot(pairs, aes(reason_b, reason_a, fill = value)) +
    suppressWarnings(geom_tile(aes(text = ifelse(
      reason_a == reason_b,
      paste0(numbered(reason_a), "<br>", scales::comma(papers), " papers"),
      paste0(numbered(reason_a), " + ", numbered(reason_b), "<br>",
             scales::comma(papers), " papers (",
             scales::percent(share, accuracy = 0.1), " of the papers citing ",
             reason_a, ")<br>Jaccard: ", scales::percent(jaccard, accuracy = 0.1))
    )))) +
    scale_x_discrete(labels = function(reason) as.character(rank[reason])) +
    scale_y_discrete(labels = numbered) +
    fill_scale +
    labs(x = "Reason number", y = NULL,
         fill = if (proportion) "Jaccard index" else "Papers", title = title) +
    theme_minimal() +
    theme(panel.grid = element_blank())
}

#' Bar plot of the number of distinct retraction reasons per year
#'
#' Counts how many different reasons are cited by the retractions of each
#' year. Reasons are split and cleaned as in [compute_top_reasons_over_time()],
#' and a reason counts once per year however many retractions cite it.
#'
#' @inheritParams plot_number_of_total_retractions_per_year
#' @inheritParams compute_top_reasons_over_time
#' @return A ggplot object. Its data has columns `year` and `reasons`.
#' @export
plot_number_of_distinct_reasons_per_year <- function(retraction_data,
                                                     year_col = "publication_year",
                                                     year_limits = NULL,
                                                     exclude_reasons = NULL,
                                                     title = "Number of distinct retraction reasons per year",
                                                     colour = "#1b9e77") {
  counts <- yearly_reason_counts(retraction_data, year_col,
                                 min_retractions_per_year = 0, year_limits,
                                 exclude_reasons)$reason_counts %>%
    count(year, name = "reasons")

  ggplot(counts, aes(year, reasons)) +
    geom_col(fill = colour) +
    labs(
      x = if (year_col == "publication_year") "Publication year" else "Retraction year",
      y = "Number of distinct reasons",
      title = title
    ) +
    theme_minimal()
}

#' Timeline of the first year each retraction reason was cited
#'
#' For every reason, finds the first year in which a retraction cited it and
#' plots one row per reason, ordered from the oldest (top) to the newest
#' (bottom): a point at the first year and a line from there to the last
#' year the reason was cited (hollow point) or, with `show_last = FALSE`, to
#' the end of the period. The first year is always computed on all of `retraction_data`;
#' `year_limits` only selects which reasons are shown (those first cited
#' within the limits), so a reason never looks newer than it is. The title
#' says how many reasons were first cited before the period. Reasons are
#' split and cleaned as in [compute_top_reasons_over_time()].
#'
#' With about a hundred reasons the plot needs to be tall, e.g.
#' `ggplotly(p, height = 1400)` or a large `fig-height` chunk option.
#'
#' @inheritParams plot_number_of_total_retractions_per_year
#' @inheritParams compute_top_reasons_over_time
#' @param show_last If `TRUE`, each line ends at the last year the reason was
#'   cited (within `year_limits`), marked with a hollow point. If `FALSE`,
#'   every line runs to the end of the period.
#' @param reason_list Optional character vector (or list) of reasons to plot,
#'   e.g. the output of [find_reasons_not_reported_in_year()]. All reasons
#'   if `NULL`.
#' @return A ggplot object. Its data has one row per reason shown with
#'   columns `Reason`, `first_year` and `n` (first year and number of
#'   retractions citing the reason that year), `last_year` and `last_n` (the
#'   same for the last year it was cited) and `line_end` (end of the line).
#' @export
plot_first_year_occurrence_per_reason <- function(retraction_data,
                                                  year_col = "publication_year",
                                                  year_limits = NULL,
                                                  exclude_reasons = NULL,
                                                  colour = "#1b9e77",
                                                  show_last = TRUE,
                                                  reason_list = NULL) {
  reason_counts <- yearly_reason_counts(retraction_data, year_col,
                                        min_retractions_per_year = 0,
                                        year_limits = NULL,
                                        exclude_reasons)$reason_counts
  period_end <- max(reason_counts$year)
  if (!is.null(year_limits)) {
    period_end <- min(period_end, year_limits[2])
  }
  first_years <- reason_counts %>%
    group_by(Reason) %>%
    slice_min(year, n = 1, with_ties = FALSE) %>%
    ungroup() %>%
    select(Reason, first_year = year, n)
  # Last year cited up to the end of the period
  last_years <- reason_counts %>%
    filter(year <= period_end) %>%
    group_by(Reason) %>%
    slice_max(year, n = 1, with_ties = FALSE) %>%
    ungroup() %>%
    select(Reason, last_year = year, last_n = n)
  first_years <- first_years %>%
    inner_join(last_years, by = "Reason") %>%
    mutate(line_end = if (show_last) last_year else period_end)
  if (!is.null(reason_list)) {
    first_years <- filter(first_years,
                          Reason %in% as.character(unlist(reason_list)))
  }

  title <- "First year each retraction reason was cited"
  if (!is.null(year_limits)) {
    n_before <- sum(first_years$first_year < year_limits[1])
    first_years <- first_years %>%
      filter(first_year >= year_limits[1], first_year <= year_limits[2])
    if (n_before > 0) {
      title <- paste0(title, "\n(", n_before,
                      if (n_before == 1) " reason" else " reasons",
                      " first cited before ", year_limits[1], " not shown)")
    }
  }
  # Oldest reasons at the top
  first_years <- first_years %>%
    arrange(first_year, Reason) %>%
    mutate(Reason = factor(Reason, levels = rev(Reason)))

  hover <- function(label, year, n) {
    paste0(label, year, " (", n, ifelse(n == 1, " retraction)", " retractions)"))
  }
  p <- ggplot(first_years, aes(y = Reason)) +
    geom_segment(aes(x = first_year, xend = line_end, yend = Reason),
                 colour = colour, alpha = if (show_last) 0.5 else 0.25)
  # `text` is ignored by ggplot2 but shown in the ggplotly() hover text.
  # Last years are drawn first so that, for a reason cited in a single year,
  # the filled first-year point stays visible on top
  if (show_last) {
    p <- p +
      suppressWarnings(geom_point(aes(
        x = last_year,
        text = paste0(Reason, "<br>", hover("Last cited: ", last_year, last_n))
      ), colour = colour, size = 2, shape = 21, fill = "white"))
  }
  p +
    suppressWarnings(geom_point(aes(
      x = first_year,
      text = paste0(Reason, "<br>", hover("First cited: ", first_year, n))
    ), colour = colour, size = 2)) +
    labs(
      x = if (year_col == "publication_year") "Publication year" else "Retraction year",
      y = NULL,
      title = title
    ) +
    theme_minimal() +
    theme(panel.grid.major.y = element_blank(),
          axis.text.y = element_text(size = 7))
}

# Yearly proportion of `data_a` retractions citing each reason minus that of
# `data_b`, as in compute_top_reasons_over_time(). Returns columns year,
# Reason, n_a, total_a, proportion_a (and the same for _b) and difference,
# for the years present in both datasets.
yearly_reason_proportion_differences <- function(data_a, data_b, reasons_list,
                                                 year_col, year_limits,
                                                 min_retractions_per_year) {
  proportions <- lapply(list(data_a, data_b), function(data) {
    compute_top_reasons_over_time(
      data,
      n_top = NULL,
      year_col = year_col,
      min_retractions_per_year = min_retractions_per_year,
      year_limits = year_limits,
      reasons_list = reasons_list
    ) %>%
      select(year, Reason, n, total, proportion)
  })

  # Only years present in both datasets can be compared
  inner_join(proportions[[1]], proportions[[2]],
             by = c("year", "Reason"),
             suffix = c("_a", "_b")) %>%
    mutate(difference = proportion_a - proportion_b)
}

#' ROC curve and area under the curve of a binary classifier
#'
#' Predicts with `model` the probability of `targets[1]` for the rows of
#' `data` whose `column` is one of `targets`, and plots the ROC curve: the
#' true positive rate (share of `targets[1]` rows above the threshold)
#' against the false positive rate (share of `targets[2]` rows above it) for
#' every threshold. The title shows the area under the curve (AUC): 0.5 for
#' a model no better than chance (dashed diagonal) and 1 for a perfect one.
#'
#' @param model A model whose `predict(model, data, type = "response")`
#'   gives the probability of `targets[1]`, e.g. the output of
#'   [train_logistic_regressor()].
#' @param data Data to evaluate, ideally not used for training (e.g. the
#'   `test` element of [divide_by()]).
#' @param targets The positive (`targets[1]`) and negative (`targets[2]`)
#'   classes. By default, those stored in `model` by
#'   [train_logistic_regressor()].
#' @param column Column with the class of each row.
#' @param colour Colour of the curve.
#' @return A ggplot object. Its data has one row per threshold with columns
#'   `threshold`, `fpr` and `tpr`, and its `auc` element has the AUC.
#' @export
plot_auc <- function(model, data, targets = model$targets,
                     column = "country_class", colour = "#1b9e77") {
  data <- data[data[[column]] %in% targets, ]
  probability <- stats::predict(model, newdata = data, type = "response")
  roc <- roc_curve(probability, data[[column]] == targets[1])
  auc <- sum(diff(roc$fpr) * (utils::head(roc$tpr, -1) + utils::tail(roc$tpr, -1)) / 2)

  p <- ggplot(roc, aes(fpr, tpr)) +
    geom_abline(intercept = 0, slope = 1, linetype = "dashed", colour = "grey50") +
    geom_path(colour = colour) +
    # `text` is ignored by ggplot2 but shown in the ggplotly() hover text
    suppressWarnings(geom_point(aes(text = paste0(
      "Threshold: ", signif(threshold, 3),
      "<br>True positive rate: ", scales::percent(tpr, accuracy = 0.1),
      "<br>False positive rate: ", scales::percent(fpr, accuracy = 0.1)
    )), colour = colour, size = 0.5)) +
    scale_x_continuous(labels = scales::label_percent()) +
    scale_y_continuous(labels = scales::label_percent()) +
    coord_equal() +
    labs(
      x = paste0("False positive rate (", targets[2], " predicted as ", targets[1], ")"),
      y = paste0("True positive rate (", targets[1], " predicted as ", targets[1], ")"),
      title = paste0("ROC curve: ", targets[1], " vs ", targets[2],
                     " (AUC = ", format(round(auc, 3), nsmall = 3), ")")
    ) +
    theme_minimal()
  p$auc <- auc
  p
}

# False and true positive rates for every threshold of `score`, from the
# highest threshold (no positive predicted) to the lowest (all predicted).
# Tied scores share one threshold, so ties give a diagonal step.
roc_curve <- function(score, is_positive) {
  ordered <- tibble(score = score, is_positive = is_positive) %>%
    group_by(threshold = score) %>%
    summarise(tp = sum(is_positive), fp = sum(!is_positive), .groups = "drop") %>%
    arrange(desc(threshold))
  bind_rows(
    tibble(threshold = Inf, tpr = 0, fpr = 0),
    tibble(threshold = ordered$threshold,
           tpr = cumsum(ordered$tp) / sum(is_positive),
           fpr = cumsum(ordered$fp) / sum(!is_positive))
  )
}

#' Proportion of each publisher's retractions citing a reason
#'
#' For every publisher in `publisher_list`, plots one row with the proportion
#' of its retracted papers (distinct `Record ID`s) that cite `reason`, and
#' optionally its exact (Clopper-Pearson) binomial confidence interval.
#' Rows are sorted from the highest to the lowest proportion. Reasons are
#' split and cleaned as in [compute_top_reasons_over_time()] and matched
#' exactly.
#'
#' @param retraction_data Output of [load_retraction_data()], or a subset of
#'   it (e.g. without mass retractions).
#' @param reason A single retraction reason.
#' @param publisher_list Character vector of publishers, or a data frame with
#'   a `Publisher` column (e.g. the output of
#'   [count_number_of_retractions_per_column()] for `"Publisher"`).
#' @param year_limits Optional length-2 vector with the first and last year
#'   (inclusive) of the retractions used. All retractions if `NULL`.
#' @param year_col Year column used by `year_limits`, `"publication_year"`
#'   (the default) or `"retraction_year"`.
#' @param confidence_interval If `TRUE`, draws the binomial confidence
#'   interval of each proportion.
#' @param conf_level Confidence level of the intervals.
#' @param colour Colour of the points and intervals.
#' @return A ggplot object. Its data has one row per publisher with columns
#'   `Publisher`, `papers` (retractions citing the reason), `total`
#'   (retractions of the publisher), `proportion`, `lower` and `upper`.
#' @export
plot_reason_proportion_per_publisher <- function(retraction_data,
                                                 reason,
                                                 publisher_list,
                                                 year_limits = NULL,
                                                 year_col = "publication_year",
                                                 confidence_interval = TRUE,
                                                 conf_level = 0.95,
                                                 colour = "#1b9e77") {
  if (length(reason) != 1) {
    stop("`reason` must be a single reason, got ", length(reason), ".")
  }
  if (is.data.frame(publisher_list)) {
    publisher_list <- publisher_list$Publisher
  }

  papers <- retraction_data %>%
    filter(Publisher %in% publisher_list) %>%
    distinct(`Record ID`, Publisher, year = .data[[year_col]], Reason)
  if (!is.null(year_limits)) {
    papers <- papers %>%
      filter(!is.na(year), year >= year_limits[1], year <= year_limits[2])
  }
  cites_reason <- papers %>%
    separate_rows(Reason, sep = ";") %>%
    filter(str_trim(Reason) == reason) %>%
    distinct(`Record ID`) %>%
    pull(`Record ID`)

  proportions <- papers %>%
    distinct(`Record ID`, Publisher) %>%
    group_by(Publisher) %>%
    summarise(papers = sum(`Record ID` %in% cites_reason),
              total = n(), .groups = "drop") %>%
    mutate(proportion = papers / total,
           lower = binomial_ci(papers, total, conf_level)$lower,
           upper = binomial_ci(papers, total, conf_level)$upper) %>%
    arrange(proportion, desc(Publisher)) %>%
    mutate(Publisher = factor(Publisher, levels = Publisher))

  p <- ggplot(proportions, aes(proportion, Publisher))
  if (confidence_interval) {
    # Segments rather than error bars, as ggplotly() keeps their height
    p <- p + geom_segment(aes(x = lower, xend = upper, yend = Publisher),
                          colour = colour, alpha = 0.5, linewidth = 0.6)
  }
  p +
    # `text` is ignored by ggplot2 but shown in the ggplotly() hover text
    suppressWarnings(geom_point(aes(text = paste0(
      Publisher, "<br>", scales::comma(papers), " of ", scales::comma(total),
      " retractions (", scales::percent(proportion, accuracy = 0.1), ")",
      if (confidence_interval) {
        paste0("<br>", round(100 * conf_level), "% CI: ",
               scales::percent(lower, accuracy = 0.1), " - ",
               scales::percent(upper, accuracy = 0.1))
      } else ""
    )), colour = colour, size = 2.5)) +
    scale_x_continuous(labels = scales::label_percent()) +
    labs(
      x = paste0("Proportion of the publisher's retractions",
                 if (confidence_interval) paste0(" (", round(100 * conf_level), "% CI)") else ""),
      y = NULL,
      title = reason
    ) +
    theme_minimal()
}

#' Heterogeneity of reason proportions among groups
#'
#' For every reason in `reason_list`, measures how much the proportion of
#' retractions citing it varies among the groups in `group_list` (e.g.
#' publishers or countries) beyond what sampling noise alone would give.
#' Each group's proportion is taken on the log-odds scale, as in a
#' random-effects meta-analysis of proportions, and summarised by:
#'
#' * `I2`: the share of the variation among groups that is real rather than
#'   sampling noise (0 when all groups could share one true proportion,
#'   close to 1 when they clearly differ).
#' * `tau`: the standard deviation of the groups' true log-odds
#'   (Paule-Mandel estimate, which always lies within its Q-profile
#'   confidence interval).
#' * `p_value`: Cochran's Q test of all groups having the same proportion.
#'
#' The plot shows `tau` by default. I2 depends on the group sizes: with
#' hundreds of retractions per group almost any difference exceeds sampling
#' noise, so I2 is close to 100% for every reason and does not tell them
#' apart, while `tau` measures how large the differences are. Both are always
#' in the plot data and in the hover text.
#'
#' Confidence intervals of `tau` and `I2` use the Q-profile method. Groups
#' are counted per distinct `Record ID`, so with `group_col = "Country"` a
#' paper with several countries counts once in each. Groups with no
#' retractions in the period are left out, and a 0.5 continuity correction
#' is added to proportions of exactly 0 or 1.
#'
#' @param retraction_data Output of [load_retraction_data()], or a subset of
#'   it (e.g. without mass retractions).
#' @param group_list Character vector of groups, or a data frame with a
#'   `group_col` column (e.g. the output of
#'   [count_number_of_retractions_per_column()]).
#' @param reason_list Character vector (or list) of reasons.
#' @param group_col Column defining the groups, e.g. `"Publisher"` or
#'   `"Country"`.
#' @param measure Value plotted: `"tau"` or `"I2"`.
#' @param year_limits Optional length-2 vector with the first and last year
#'   (inclusive) of the retractions used. All retractions if `NULL`.
#' @param year_col Year column used by `year_limits`.
#' @param conf_level Confidence level of the intervals.
#' @param colour Colour of the points and intervals.
#' @return A ggplot object. Its data has one row per reason with columns
#'   `Reason`, `groups`, `Q`, `p_value`, `tau`, `tau_lower`, `tau_upper`,
#'   `I2`, `I2_lower`, `I2_upper`, `min_proportion` and `max_proportion`.
#' @export
plot_reason_heterogeneity <- function(retraction_data,
                                      group_list,
                                      reason_list,
                                      group_col = "Publisher",
                                      measure = c("tau", "I2"),
                                      year_limits = NULL,
                                      year_col = "publication_year",
                                      conf_level = 0.95,
                                      colour = "#1b9e77") {
  measure <- match.arg(measure)
  counts <- group_reason_counts(retraction_data, group_list, reason_list,
                                group_col, year_limits, year_col)

  heterogeneity <- counts %>%
    group_by(Reason) %>%
    group_modify(function(d, key) {
      as_tibble(c(proportion_heterogeneity(d$papers, d$total, conf_level),
                  list(min_proportion = min(d$papers / d$total),
                       max_proportion = max(d$papers / d$total))))
    }) %>%
    ungroup() %>%
    arrange(.data[[measure]]) %>%
    mutate(Reason = factor(Reason, levels = Reason))

  # "Publisher" -> "publishers", "Country" -> "countries"
  group_name <- sub("y$", "ie", tolower(group_col))
  n_groups <- length(unique(counts$group))
  value <- measure
  lower <- paste0(measure, "_lower")
  upper <- paste0(measure, "_upper")
  ggplot(heterogeneity, aes(.data[[value]], Reason)) +
    # Segments rather than error bars, as ggplotly() keeps their height
    geom_segment(aes(x = .data[[lower]], xend = .data[[upper]], yend = Reason),
                 colour = colour, alpha = 0.5, linewidth = 0.6) +
    # `text` is ignored by ggplot2 but shown in the ggplotly() hover text
    suppressWarnings(geom_point(aes(text = paste0(
      Reason,
      "<br>I2: ", scales::percent(I2, accuracy = 0.1), " (", round(100 * conf_level), "% CI ",
      scales::percent(I2_lower, accuracy = 0.1), " - ", scales::percent(I2_upper, accuracy = 0.1), ")",
      "<br>tau (log-odds): ", formatC(tau, format = "f", digits = 2), " (",
      formatC(tau_lower, format = "f", digits = 2), " - ",
      formatC(tau_upper, format = "f", digits = 2), ")",
      "<br>Q test p-value: ", signif(p_value, 3),
      "<br>Proportions from ", scales::percent(min_proportion, accuracy = 0.1),
      " to ", scales::percent(max_proportion, accuracy = 0.1), " in ", groups, " groups"
    )), colour = colour, size = 2.5)) +
    scale_x_continuous(labels = if (measure == "I2") scales::label_percent() else waiver(),
                       limits = if (measure == "I2") c(0, 1) else c(0, NA)) +
    labs(
      x = if (measure == "I2") {
        paste0("I\u00b2: variation among ", group_name, "s beyond sampling noise (",
               round(100 * conf_level), "% CI)")
      } else {
        paste0("\u03c4: SD of the true log-odds among ", group_name, "s (",
               round(100 * conf_level), "% CI)")
      },
      y = NULL,
      title = paste0("Heterogeneity of reason proportions among ", n_groups, " ",
                     if (n_groups == 1) tolower(group_col) else paste0(group_name, "s"))
    ) +
    theme_minimal()
}

# Papers of each group in `group_list` (column `group_col`) retracted within
# `year_limits` (`total`) and those citing each reason in `reason_list`
# (`papers`), with one row per group and reason. Papers are counted per
# distinct `Record ID`; groups without papers in the period are left out.
group_reason_counts <- function(retraction_data, group_list, reason_list,
                                group_col, year_limits, year_col) {
  if (is.data.frame(group_list)) {
    group_list <- group_list[[group_col]]
  }
  reason_list <- as.character(unlist(reason_list))

  papers <- retraction_data %>%
    filter(.data[[group_col]] %in% group_list) %>%
    distinct(`Record ID`, group = .data[[group_col]], year = .data[[year_col]], Reason)
  if (!is.null(year_limits)) {
    papers <- papers %>%
      filter(!is.na(year), year >= year_limits[1], year <= year_limits[2])
  }
  totals <- count(distinct(papers, `Record ID`, group), group, name = "total")
  citing <- papers %>%
    separate_rows(Reason, sep = ";") %>%
    mutate(Reason = str_trim(Reason)) %>%
    filter(Reason %in% reason_list) %>%
    distinct(`Record ID`, group, Reason) %>%
    count(group, Reason, name = "papers")
  tidyr::crossing(totals, Reason = reason_list) %>%
    left_join(citing, by = c("group", "Reason")) %>%
    mutate(papers = coalesce(papers, 0L))
}

#' Boxplots of the reason proportions among groups
#'
#' One row per reason in `reason_list` with a boxplot of the proportion of
#' retractions citing the reason in each group of `group_list` (e.g. each
#' publisher), over all the years in `year_limits` together (papers citing
#' the reason divided by all the papers of the group retracted in the
#' period). As in a standard (Tukey) boxplot, the box goes from the first
#' to the third quartile, the thick line is the median and the whiskers reach
#' the most extreme proportions within 1.5 times the interquartile range
#' (IQR) from the box. Groups beyond the whiskers are outliers, drawn as
#' asterisks; every other group is drawn as a small point, so that each
#' group's name and counts can be seen in the ggplotly() hover text.
#' Reasons are sorted by their median proportion. Proportions are counted as
#' in [plot_reason_heterogeneity()].
#'
#' Groups in `highlight` (e.g. `"United Kingdom"`) are drawn on every row as
#' a diamond in `highlight_colour`, to compare them with the groups of the
#' boxplot. A highlighted group not in `group_list` is not part of the box
#' statistics; one that is in `group_list` is part of them and drawn as a
#' diamond instead of a point or asterisk.
#'
#' @inheritParams plot_reason_heterogeneity
#' @param colour Colour of the boxes and outliers.
#' @param highlight Optional character vector of groups to highlight.
#' @param highlight_colour Colour of the highlighted groups.
#' @return A ggplot object. Its data has one row per reason with columns
#'   `Reason`, `groups`, `min`, `q25`, `median`, `q75`, `max`,
#'   `lower_whisker`, `upper_whisker`, `outliers` (number of outlier groups)
#'   and `y` (the vertical position of the row). The other groups and the
#'   outliers, one row per reason and group, are the data of its last two
#'   layers (the outlier layer is left out when there are none), followed by
#'   the highlighted groups if any.
#' @export
plot_reason_proportions_boxplot <- function(retraction_data,
                                            group_list,
                                            reason_list,
                                            group_col = "Publisher",
                                            year_limits = NULL,
                                            year_col = "publication_year",
                                            colour = "#1b9e77",
                                            highlight = NULL,
                                            highlight_colour = "red") {
  if (is.data.frame(group_list)) {
    group_list <- group_list[[group_col]]
  }
  all_counts <- group_reason_counts(retraction_data, union(group_list, highlight),
                                    reason_list, group_col, year_limits, year_col) %>%
    mutate(proportion = papers / total)
  # The highlighted groups only enter the box statistics if they are in
  # `group_list`
  counts <- filter(all_counts, group %in% group_list)
  highlighted <- filter(all_counts, group %in% highlight)
  if (nrow(counts) == 0) {
    return(empty_plot("No retractions to show"))
  }

  summary <- counts %>%
    group_by(Reason) %>%
    summarise(groups = n(),
              min = min(proportion),
              q25 = stats::quantile(proportion, 0.25, names = FALSE),
              median = stats::median(proportion),
              q75 = stats::quantile(proportion, 0.75, names = FALSE),
              max = max(proportion),
              # Whiskers end at the most extreme proportions within 1.5 IQR
              lower_whisker = min(proportion[proportion >= q25 - 1.5 * (q75 - q25)]),
              upper_whisker = max(proportion[proportion <= q75 + 1.5 * (q75 - q25)]),
              outliers = sum(proportion < lower_whisker | proportion > upper_whisker),
              .groups = "drop") %>%
    arrange(median, Reason) %>%
    mutate(y = seq_len(n()))
  counts <- counts %>%
    left_join(select(summary, Reason, y, lower_whisker, upper_whisker), by = "Reason") %>%
    mutate(is_outlier = proportion < lower_whisker | proportion > upper_whisker)
  outliers <- filter(counts, is_outlier, !group %in% highlight)
  inliers <- filter(counts, !is_outlier, !group %in% highlight)
  highlighted <- inner_join(highlighted, select(summary, Reason, y), by = "Reason")
  hover <- function(group, Reason, proportion, papers, total, label = "") {
    paste0(group, label, "<br>", Reason, "<br>", percent(proportion),
           " (", papers, " of ", total, " retractions)")
  }

  # "Publisher" -> "publishers", "Country" -> "countries"
  group_name <- sub("y$", "ie", tolower(group_col))
  n_groups <- length(unique(counts$group))
  percent <- function(x) scales::percent(x, accuracy = 0.1)
  half_height <- 0.3
  # Drawn from the summary rather than with geom_boxplot(), as ggplotly()
  # recomputes boxplots with its own style (outliers as dots, no asterisks)
  p <- ggplot(summary) +
    geom_segment(aes(x = lower_whisker, xend = q25, y = y, yend = y),
                 colour = colour, linewidth = 0.5) +
    geom_segment(aes(x = q75, xend = upper_whisker, y = y, yend = y),
                 colour = colour, linewidth = 0.5) +
    geom_segment(aes(x = lower_whisker, xend = lower_whisker,
                     y = y - half_height / 2, yend = y + half_height / 2),
                 colour = colour, linewidth = 0.5) +
    geom_segment(aes(x = upper_whisker, xend = upper_whisker,
                     y = y - half_height / 2, yend = y + half_height / 2),
                 colour = colour, linewidth = 0.5) +
    # `text` is ignored by ggplot2 but shown in the ggplotly() hover text
    suppressWarnings(geom_rect(aes(xmin = q25, xmax = q75,
                                   ymin = y - half_height, ymax = y + half_height,
                                   text = paste0(
                                     Reason,
                                     "<br>Minimum: ", percent(min),
                                     "<br>Lower whisker: ", percent(lower_whisker),
                                     "<br>First quartile: ", percent(q25),
                                     "<br>Median: ", percent(median),
                                     "<br>Third quartile: ", percent(q75),
                                     "<br>Upper whisker: ", percent(upper_whisker),
                                     "<br>Maximum: ", percent(max),
                                     "<br>", groups, " ", group_name, "s, ",
                                     outliers, " outlier", if_else(outliers == 1, "", "s"))),
                               fill = colour, alpha = 0.25, colour = colour)) +
    geom_segment(aes(x = median, xend = median, y = y - half_height, yend = y + half_height),
                 colour = colour, linewidth = 1.2) +
    # Every other group as a small point, for its hover text
    suppressWarnings(geom_point(
      data = inliers,
      aes(proportion, y, text = hover(group, Reason, proportion, papers, total)),
      colour = colour, alpha = 0.5, size = 1.2))
  # Outliers as asterisks (shape 8); the layer is skipped when there are
  # none, as ggplotly() fails on empty layers
  if (nrow(outliers) > 0) {
    p <- p + suppressWarnings(geom_point(
      data = outliers,
      aes(proportion, y, text = hover(group, Reason, proportion, papers, total,
                                      " (outlier)")),
      colour = colour, shape = 8, size = 2))
  }
  # Highlighted groups as diamonds (shape 18), drawn last so they are on top
  if (nrow(highlighted) > 0) {
    p <- p + suppressWarnings(geom_point(
      data = highlighted,
      aes(proportion, y, text = hover(group, Reason, proportion, papers, total)),
      colour = highlight_colour, shape = 18, size = 3))
  }
  title <- paste0("Reason proportions among ", n_groups, " ",
                  if (n_groups == 1) tolower(group_col) else paste0(group_name, "s"))
  if (length(highlight) > 0) {
    # ggplotly() drops subtitles, so the highlighted groups go in the title
    title <- paste0(title, "\n(", highlight_colour, " diamond",
                    if (length(highlight) > 1) "s", ": ",
                    paste(highlight, collapse = ", "), ")")
  }
  p +
    scale_x_continuous(labels = scales::label_percent()) +
    scale_y_continuous(breaks = summary$y, labels = summary$Reason,
                       expand = expansion(add = 0.5)) +
    labs(
      x = paste0("Proportion of each ", tolower(group_col),
                 "'s retractions citing the reason"),
      y = NULL,
      title = title
    ) +
    theme_minimal() +
    theme(panel.grid.minor.y = element_blank())
}

# Random-effects heterogeneity of k proportions papers / total on the
# log-odds scale: Cochran's Q and its p-value, Paule-Mandel tau with a
# Q-profile confidence interval, and I2 (tau^2 over tau^2 plus the typical
# within-group variance) with the interval derived from tau's. Paule-Mandel
# and the Q-profile solve the same equation, so the estimate is always within
# its interval (DerSimonian-Laird can fall outside it).
proportion_heterogeneity <- function(papers, total, conf_level = 0.95) {
  keep <- total > 0
  papers <- papers[keep]
  total <- total[keep]
  k <- length(papers)
  if (k < 2) {
    return(list(groups = k, Q = NA_real_, p_value = NA_real_, tau = NA_real_,
                tau_lower = NA_real_, tau_upper = NA_real_, I2 = NA_real_,
                I2_lower = NA_real_, I2_upper = NA_real_))
  }
  # 0.5 continuity correction for proportions of exactly 0 or 1
  correction <- ifelse(papers == 0 | papers == total, 0.5, 0)
  a <- papers + correction
  b <- total - papers + correction
  y <- log(a / b)
  v <- 1 / a + 1 / b

  generalised_q <- function(tau2) {
    w <- 1 / (v + tau2)
    sum(w * (y - sum(w * y) / sum(w))^2)
  }
  w <- 1 / v
  q <- generalised_q(0)
  df <- k - 1

  # Value of tau^2 where the generalised Q statistic equals `target` (Q
  # decreases as tau^2 grows): `df` gives the Paule-Mandel estimate and the
  # chi-squared quantiles give the Q-profile confidence interval
  alpha <- 1 - conf_level
  solve_tau2 <- function(target) {
    if (generalised_q(0) <= target) {
      return(0)
    }
    upper <- max(1, 10 * stats::var(y))
    while (generalised_q(upper) > target) {
      upper <- upper * 10
    }
    stats::uniroot(function(t) generalised_q(t) - target, c(0, upper),
                   tol = 1e-10)$root
  }
  tau2 <- solve_tau2(df)
  tau2_lower <- solve_tau2(stats::qchisq(1 - alpha / 2, df))
  tau2_upper <- solve_tau2(stats::qchisq(alpha / 2, df))

  typical_variance <- df * sum(w) / (sum(w)^2 - sum(w^2))
  i2 <- function(t2) t2 / (t2 + typical_variance)
  list(groups = k, Q = q, p_value = stats::pchisq(q, df, lower.tail = FALSE),
       tau = sqrt(tau2), tau_lower = sqrt(tau2_lower), tau_upper = sqrt(tau2_upper),
       I2 = i2(tau2), I2_lower = i2(tau2_lower), I2_upper = i2(tau2_upper))
}

# A plot with only `message`, returned when there is no data to plot, since
# ggplotly() fails on plots whose layers are empty
empty_plot <- function(message, title = NULL) {
  ggplot() +
    annotate("text", x = 0, y = 0, label = message) +
    labs(x = NULL, y = NULL, title = title) +
    theme_void()
}

#' Plot the time between publication and retraction
#'
#' For the papers published within `publication_years`, counts how many years
#' passed between the publication year and the retraction year, and shows for
#' each group the proportion of its retractions with each difference in years
#' (0 means retracted in the year it was published). The proportions of each
#' group add up to 1, so groups of different sizes can be compared.
#'
#' Papers published early in the period have had more time to be retracted
#' than those published at its end, so long differences are under-represented
#' when the period is close to the date of the data.
#'
#' @param retraction_data Cleaned retraction data, with `Record ID`,
#'   `publication_year`, `retraction_year` and `group_col`.
#' @param publication_years Range of publication years of the papers.
#' @param group_col Column used to compare groups, e.g. `"country_class"`.
#'   Papers with a missing group are left out.
#' @param title Plot title.
#' @return A ggplot object; pass it to [plotly::ggplotly()] with
#'   `tooltip = "text"` to show the counts on hover.
#' @export
plot_retraction_lag <- function(retraction_data,
                                publication_years = c(2010, 2018),
                                group_col = "country_class",
                                title = NULL) {
  require_columns(retraction_data,
                  c("Record ID", "publication_year", "retraction_year", group_col),
                  "plot_retraction_lag")
  lags <- retraction_data %>%
    filter(!is.na(.data$publication_year), !is.na(.data$retraction_year),
           !is.na(.data[[group_col]]),
           .data$publication_year >= publication_years[1],
           .data$publication_year <= publication_years[2]) %>%
    distinct(`Record ID`, group = .data[[group_col]],
             publication_year, retraction_year) %>%
    mutate(years = retraction_year - publication_year) %>%
    count(group, years, name = "retractions") %>%
    group_by(group) %>%
    mutate(total = sum(retractions), proportion = retractions / total) %>%
    ungroup()

  if (is.null(title)) {
    title <- paste0("Years between publication and retraction (papers published ",
                    publication_years[1], "-", publication_years[2], ")")
  }
  if (nrow(lags) == 0) {
    return(empty_plot("No retractions in these publication years", title))
  }
  lags$text <- paste0(lags$group,
                      "<br>Years to retraction: ", lags$years,
                      "<br>Retractions: ", scales::comma(lags$retractions),
                      " of ", scales::comma(lags$total),
                      "<br>Proportion: ", scales::percent(lags$proportion, accuracy = 0.1))

  # `text` is ignored by ggplot2 but shown in the ggplotly() hover text
  suppressWarnings(
    ggplot(lags, aes(years, proportion, fill = group, text = text)) +
      geom_col(position = position_dodge2(preserve = "single", padding = 0.1))
  ) +
    scale_x_continuous(breaks = seq(0, max(lags$years), by = 1)) +
    scale_y_continuous(labels = scales::percent) +
    labs(title = title, x = "Years between publication and retraction",
         y = "Proportion of the group's retractions", fill = NULL) +
    theme_bw() +
    theme(panel.grid.minor = element_blank())
}
