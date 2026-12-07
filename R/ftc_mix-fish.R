#' Interactive catch scenarios by stock (ggplot-based)
#'
#' Draws one facet per stock with a bar for the catch of each scenario and
#' coloured bands showing the advice range (green up to the advice, yellow up
#' to the upper bound, red above), then converts it with `plotly::ggplotly()`.
#'
#' @param data data.frame with columns `stock`, `scenario` and `catch`.
#' @param adv data.frame with columns `stock`, `scenario` and `advice`;
#'   optional `upper` and `lower` default to `advice` when missing.
#' @param xlab,ylab character. Axis labels.
#'
#' @return A plotly object.
#'
#' @noRd
plot_catchScenStk_int <- function(data, adv, #ofwhich = FALSE,
                                  xlab = "Scenario", ylab = "Catch [t]") {
  
  # Add dummy advice range values if missing
  if(!"upper" %in% names(adv)){
    adv$upper <- adv$advice
  }
  if(!"lower" %in% names(adv)){
    adv$lower <- adv$advice
  }
  
  # Add tooltip column to dataset
  data$tooltip_text <- paste("Stock:", data$stock, "<br>Catch:", round(data$catch), "t")
  
  # Create a new column in adv for the factor level positions
  adv$scenario_pos <- as.numeric(factor(adv$scenario))  # Assuming 'scenario' correlates to factor levels
  
  # Define a large number to replace Inf
  large_number <- max(data$catch, na.rm = TRUE) * 1.5
  
  # Plot
  p <- ggplot2::ggplot(data = data) + 
    ggplot2::aes(x = factor(scenario), y = catch) +
    ggplot2::facet_wrap(~ stock, scales = 'free_y') +
    
    # Add the rects to highlight the advice range
    ggplot2::geom_rect(stat = "identity", data = adv, inherit.aes = FALSE,
                       mapping = ggplot2::aes(xmin = scenario_pos - 0.25, xmax = scenario_pos + 0.25, 
                                              ymin = 0, ymax = advice),
                       fill = 'green', alpha = 0.25) +
    ggplot2::geom_rect(stat = "identity", data = adv, inherit.aes = FALSE,
                       mapping = ggplot2::aes(xmin = scenario_pos - 0.25, xmax = scenario_pos + 0.25, 
                                              ymin = advice, ymax = upper),
                       fill = 'yellow', alpha = 0.25) +
    ggplot2::geom_rect(stat = "identity", data = adv, inherit.aes = FALSE,
                       mapping = ggplot2::aes(xmin = scenario_pos - 0.25, xmax = scenario_pos + 0.25, 
                                              ymin = upper, ymax = large_number),
                       fill = 'red', alpha = 0.25) +
    
    # Add horizontal lines at advice, upper, and lower thresholds
    ggplot2::geom_hline(data = adv, mapping = ggplot2::aes(yintercept = advice), lty = 1, col = "black") +
    ggplot2::geom_hline(data = adv, mapping = ggplot2::aes(yintercept = upper), lty = 3) +
    ggplot2::geom_hline(data = adv, mapping = ggplot2::aes(yintercept = lower), lty = 3) +
    
    # Add the bar plot for actual catch values
    ggplot2::geom_col(width = 0.5, fill = "grey35", color = "grey35") +
    
    # Scale y axis
    ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0, 0.05))) +
    
    # Labels
    ggplot2::xlab(label = xlab) +
    ggplot2::ylab(label = ylab) +
    
    # Theme adjustments
    ggplot2::theme(
      text = ggplot2::element_text(size = 10), 
      legend.position = "none",
      axis.text.x = ggplot2::element_text(angle = 90, vjust = 0.5, hjust = 1)
    )

  # Convert to interactive plot
  plotly::ggplotly(p, tooltip = c("tooltip_text"))
}




#' Catch scenarios by stock (directly assembled Plotly figure)
#'
#' Compact Plotly version of [plot_catchScenStk_int()]: one panel per stock,
#' bars of catch per scenario and the advice range drawn behind them. Panels
#' are packed in a grid of at most three columns.
#'
#' @param data data.frame with columns `stock`, `scenario` and numeric `catch`.
#' @param adv data.frame with columns `stock` and `advice`; optional `upper`
#'   and `lower` default to `advice` when missing.
#' @param refTable,ofwhich Kept for compatibility with existing calls; they do
#'   not change the plot.
#' @param xlab,ylab character. Axis labels.
#' @param title character or `NULL`. Plot title.
#' @param source_note character or `NULL`. Note shown below the plot.
#' @param min_height numeric. Minimum figure height in pixels.
#' @param row_height numeric. Drawing height reserved for each panel row, in
#'   pixels, excluding margins.
#'
#' @return A plotly object.
#'
#' @noRd
plot_catchScenStk_plotly <- function(
    data, adv, refTable,
    ofwhich = FALSE,
    xlab = "Scenarios",
    ylab = "Catch (tonnes)",
    title = NULL,
    source_note = NULL,
    min_height = 400,
    row_height = 200) {

  

  stopifnot(all(c("stock", "scenario", "catch") %in% names(data)))
  stopifnot(all(c("stock", "advice") %in% names(adv)))
  if (length(min_height) != 1L || !is.finite(min_height) || min_height <= 0) {
    stop("min_height must be a positive number.", call. = FALSE)
  }
  if (length(row_height) != 1L || !is.finite(row_height) || row_height <= 0) {
    stop("row_height must be a positive number.", call. = FALSE)
  }

  # refTable and ofwhich are retained for compatibility with existing calls.
  # As in the supplied function, neither changes the current plot.
  data <- as.data.frame(data)
  adv <- as.data.frame(adv)
  data$stock <- as.character(data$stock)
  data$scenario <- as.character(data$scenario)
  adv$stock <- as.character(adv$stock)

  if (!"upper" %in% names(adv)) adv$upper <- adv$advice
  if (!"lower" %in% names(adv)) adv$lower <- adv$advice

  data <- data[data$stock %in% adv$stock, , drop = FALSE]
  stocks <- unique(data$stock)
  n_stocks <- length(stocks)
  if (n_stocks == 0L) stop("No stock data available to plot.", call. = FALSE)
  if (anyNA(stocks)) stop("Stock identifiers must not be missing.", call. = FALSE)
  if (!is.numeric(data$catch)) stop("data$catch must be numeric.", call. = FALSE)

  # Preserve the original scenario order, followed by other names alphabetically.
  data_scenarios <- unique(data$scenario)
  priority_order <- c("min", "max", "sq_E", "min_exzero", "min_range")
  global_x <- c(
    intersect(priority_order, data_scenarios),
    sort(setdiff(data_scenarios, priority_order))
  )
  n_cat <- length(global_x)
  if (n_cat == 0L) stop("No scenario names available to plot.", call. = FALSE)
  data$idx <- match(data$scenario, global_x)

  # Keep the previous grid packing, including 2 x 2 for four stocks.
  n_rows <- ceiling(n_stocks / min(3L, n_stocks))
  n_cols <- ceiling(n_stocks / n_rows)

  # Fixed gaps: 36 pixels between rows; 4% of drawing width between columns.
  # row_height now reserves drawing space for each panel, excluding margins.
  top_margin <- 190
  bottom_margin <- 170
  vertical_gap <- 36
  horizontal_gap <- 0.04
  fig_height <- max(
    min_height,
    top_margin + bottom_margin +
      n_rows * row_height + (n_rows - 1L) * vertical_gap
  )
  inner_height <- fig_height - top_margin - bottom_margin
  panel_height <- (inner_height - (n_rows - 1L) * vertical_gap) / n_rows
  panel_width <- (1 - (n_cols - 1L) * horizontal_gap) / n_cols

  x_domains <- lapply(seq_len(n_cols), function(column) {
    domain_left <- (column - 1L) * (panel_width + horizontal_gap)
    pmax(0, pmin(1, c(domain_left, domain_left + panel_width)))
  })

  stock_rows <- split(
    seq_len(nrow(data)),
    factor(data$stock, levels = stocks),
    drop = TRUE
  )
  advice_rows <- match(stocks, adv$stock)

  axis_ref <- function(axis, index) {
    paste0(axis, if (index == 1L) "" else as.character(index))
  }
  axis_name <- function(axis, index) {
    paste0(axis, "axis", if (index == 1L) "" else as.character(index))
  }

  # Ordinary Plotly figure data: no deprecated layout(height = ...) call.
  figure_layout <- list(
    height = fig_height,
    barmode = "group",
    bargap = 0.2,
    showlegend = TRUE,
    margin = list(l = 80, b = bottom_margin, t = top_margin, r = 20),
    legend = list(
      orientation = "h",
      x = 0.5,
      y = 1 + 45 / inner_height,
      yref = "paper",
      xanchor = "center",
      yanchor = "bottom"
    )
  )

  if (!is.null(title)) {
    figure_layout$title <- list(
      text = title,
      x = 0.5,
      xref = "container",
      xanchor = "center",
      y = 1,
      yref = "container",
      yanchor = "top",
      pad = list(t = 20)
    )
  }

  # One shared scenario axis per column, at its lowest occupied panel.
  for (column in seq_len(n_cols)) {
    bottom_panel <- max(seq.int(column, n_stocks, by = n_cols))
    figure_layout[[axis_name("x", column)]] <- list(
      domain = x_domains[[column]],
      anchor = axis_ref("y", bottom_panel),
      type = "linear",
      title = list(text = ""),
      tickangle = 45,
      tickmode = "array",
      tickvals = seq_len(n_cat),
      ticktext = global_x,
      tickfont = list(size = 12),
      range = c(0.5, n_cat + 0.5),
      automargin = TRUE
    )
  }

  traces <- vector("list", 7L * n_stocks + 3L)
  trace_count <- 0L
  append_trace <- function(trace) {
    trace_count <<- trace_count + 1L
    traces[[trace_count]] <<- trace
  }
  shapes <- vector("list", 3L * n_stocks)
  shape_count <- 0L
  annotations <- vector("list", n_stocks)

  zone_names <- c("Below advice", "Within advice range", "Above advice")
  zone_groups <- c("zone_green", "zone_yellow", "zone_red")
  zone_colours <- c(
    "rgba(0,128,0,0.15)",
    "rgba(255,215,0,0.15)",
    "rgba(255,0,0,0.15)"
  )
  zone_legend_colours <- c(
    "rgba(0,128,0,0.45)",
    "rgba(255,215,0,0.55)",
    "rgba(255,0,0,0.45)"
  )
  line_names <- c(
    advice = "Advice",
    upper = "F<sub>MSY upper</sub>",
    lower = "F<sub>MSY lower</sub>"
  )
  line_dashes <- c(advice = "solid", upper = "dash", lower = "dot")
  line_hover <- c(
    advice = "Advice (tonnes): %{y:.0f}<extra></extra>",
    upper = "Upper limit (tonnes): %{y:.0f}<extra></extra>",
    lower = "Lower limit (tonnes): %{y:.0f}<extra></extra>"
  )
  line_legend_shown <- c(advice = FALSE, upper = FALSE, lower = FALSE)
  x_left <- 0.5
  x_right <- n_cat + 0.5
  x_zone <- c(x_left, seq_len(n_cat), x_right)
  polygon_x <- c(x_left, x_right, x_right, x_left, x_left)

  for (i in seq_along(stocks)) {
    fishstock <- stocks[[i]]
    stock_data <- data[stock_rows[[i]], , drop = FALSE]
    stock_adv <- adv[advice_rows[[i]], , drop = FALSE]
    thresholds <- c(
      advice = as.numeric(stock_adv$advice),
      upper = as.numeric(stock_adv$upper),
      lower = as.numeric(stock_adv$lower)
    )

    row <- (i - 1L) %/% n_cols + 1L
    column <- (i - 1L) %% n_cols + 1L
    xref <- axis_ref("x", column)
    yref <- axis_ref("y", i)
    y_top <- 1 - (row - 1L) * (panel_height + vertical_gap) / inner_height
    y_domain <- pmax(0, pmin(1, c(y_top - panel_height / inner_height, y_top)))

    values <- c(stock_data$catch, thresholds)
    values <- values[is.finite(values)]
    max_y <- if (length(values)) max(c(0, values)) * 1.1 else 1
    if (!is.finite(max_y) || max_y <= 0) max_y <- 1

    # Preserve the supplied zone rule: advice and upper define the bands.
    # The lower reference value is drawn as a line, not used as a band edge.
    zone_bounds <- thresholds[c("advice", "upper")]
    zone_bounds <- zone_bounds[is.finite(zone_bounds)]
    if (length(zone_bounds)) {
      y_lo <- min(zone_bounds)
      y_hi <- max(zone_bounds)
      zone_bottom <- c(0, y_lo, y_hi)
      zone_top <- c(y_lo, y_hi, max_y)

      for (zone in seq_along(zone_names)) {
        shape_count <- shape_count + 1L
        shapes[[shape_count]] <- list(
          type = "rect",
          xref = xref, yref = yref,
          x0 = x_left, x1 = x_right,
          y0 = zone_bottom[[zone]], y1 = zone_top[[zone]],
          fillcolor = zone_colours[[zone]],
          line = list(width = 0),
          layer = "below"
        )

        # Keep nearly invisible hover fills separate from the visible shapes.
        # hoverinfo='text' preserves zone tooltips without 'trace xx' labels.
        append_trace(list(
          type = "scatter", mode = "lines",
          x = polygon_x,
          y = c(
            zone_bottom[[zone]], zone_bottom[[zone]],
            zone_top[[zone]], zone_top[[zone]], zone_bottom[[zone]]
          ),
          xaxis = xref, yaxis = yref,
          fill = "toself",
          fillcolor = "rgba(0,0,0,0.001)",
          line = list(width = 0, color = "rgba(0,0,0,0)"),
          hoveron = "fills",
          hoverinfo = "text",
          text = zone_names[[zone]],
          name = "",
          showlegend = FALSE
        ))
      }
    }

    if (i == 1L) {
      # Preserve the existing explanatory zone legend entries.
      for (zone in seq_along(zone_names)) {
        append_trace(list(
          type = "scatter", mode = "markers",
          x = 1, y = 0,
          xaxis = xref, yaxis = yref,
          marker = list(
            symbol = "square", size = 16,
            color = zone_legend_colours[[zone]]
          ),
          name = zone_names[[zone]],
          legendgroup = zone_groups[[zone]],
          legendrank = zone,
          visible = "legendonly",
          showlegend = TRUE,
          hoverinfo = "skip"
        ))
      }
    }

    # Retain all three finite reference lines, including coincident values.
    for (key in names(line_names)) {
      value <- thresholds[[key]]
      if (!is.finite(value)) next

      append_trace(list(
        type = "scatter", mode = "lines",
        x = x_zone,
        y = rep(value, length(x_zone)),
        xaxis = xref, yaxis = yref,
        line = list(color = "#6e6e6e", width = 2, dash = line_dashes[[key]]),
        name = line_names[[key]],
        legendgroup = paste0("line_", key),
        legendrank = 3L + match(key, names(line_names)),
        showlegend = !line_legend_shown[[key]],
        hovertemplate = line_hover[[key]]
      ))
      line_legend_shown[[key]] <- TRUE
    }

    append_trace(list(
      type = "bar",
      x = stock_data$idx,
      y = stock_data$catch,
      xaxis = xref, yaxis = yref,
      marker = list(color = "#707070"),
      opacity = 1,
      name = "Catch bars",
      legendgroup = "bars",
      showlegend = FALSE,
      hovertemplate = paste0(
        "Stock: ", fishstock, "<br>",
        "Scenario: %{customdata}<br>",
        "Catches (tonnes): %{y:.0f}<extra></extra>"
      ),
      customdata = stock_data$scenario
    ))

    figure_layout[[axis_name("y", i)]] <- list(
      domain = y_domain,
      anchor = xref,
      type = "linear",
      title = list(text = ""),
      range = c(0, max_y),
      automargin = TRUE
    )
    annotations[[i]] <- list(
      x = mean(x_domains[[column]]),
      y = y_top,
      yshift = 6,
      text = fishstock,
      xref = "paper", yref = "paper",
      xanchor = "center", yanchor = "bottom",
      showarrow = FALSE
    )
  }

  # Fixed pixel offsets keep labels close to the graph as its height changes.
  annotations <- c(annotations, list(
    list(
      text = ylab,
      x = 0, xshift = -65, y = 0.5,
      xref = "paper", yref = "paper",
      showarrow = FALSE,
      xanchor = "center", yanchor = "middle",
      textangle = -90,
      font = list(size = 16)
    ),
    list(
      text = xlab,
      x = 0.5, y = 0, yshift = -80,
      xref = "paper", yref = "paper",
      showarrow = FALSE,
      xanchor = "center", yanchor = "top",
      font = list(size = 16)
    )
  ))
  if (!is.null(source_note)) {
    annotations <- c(annotations, list(list(
      text = source_note,
      x = 1, y = 0, yshift = -115,
      xref = "paper", yref = "paper",
      showarrow = FALSE,
      xanchor = "right", yanchor = "top",
      align = "right",
      font = list(size = 10, color = "#707070")
    )))
  }

  figure_layout$annotations <- annotations
  figure_layout$shapes <- shapes[seq_len(shape_count)]
  figure_spec <- list(
    data = traces[seq_len(trace_count)],
    layout = figure_layout,
    source = "A"
  )

  # One figure build; no individual stock widgets or subplot() merge.
  fig <- plotly::config(plotly::as_widget(figure_spec))
  fig <- plotly::plotly_build(fig)

  

  return(fig)
}



#' Effort by fleet and stock (directly assembled Plotly figure)
#'
#' Compares quota-based effort with status quo effort for each fleet, one
#' panel per fleet, with stocks coloured through `refTable`. Stocks without a
#' colour fall back to grey.
#'
#' @param data data.frame with columns `fleet`, `stock`, `quotaEffort`,
#'   `sqEffort` and `Limitation`.
#' @param refTable data.frame with columns `stock`, `order` and `col`, giving
#'   stock order and colour; at most one row per stock.
#' @param title character or `NULL`. Plot title.
#' @param xlab,ylab character. Axis labels.
#' @param linewidthDefault,linewidthLimitation numeric. Line widths for
#'   regular and limiting stocks.
#' @param ncol positive integer. Number of panel columns.
#' @param rowHeight positive numeric. Height of each panel row in pixels.
#' @param source_note character or `NULL`. Note shown below the plot.
#' @param highlight logical. Whether to highlight limiting stocks.
#' @param limitationMarkerSize numeric. Marker size for limiting stocks.
#'
#' @return A plotly object.
#'
#' @noRd
plot_effortFltStk_plotly <- function(
    data,
    refTable,
    title = NULL,
    xlab = "Stock",
    ylab = "Effort (Thousands KW days)",
    linewidthDefault = 0.5,
    linewidthLimitation = 4,
    ncol = 4,
    rowHeight = 150,
    source_note = NULL,
    highlight = TRUE,
    limitationMarkerSize = 13) {
  required_columns <- c("fleet", "stock", "quotaEffort", "sqEffort", "Limitation")
  if (!all(required_columns %in% names(data))) {
    stop("data must contain: ", paste(required_columns, collapse = ", "),
      call. = FALSE
    )
  }
  if (!all(c("stock", "order", "col") %in% names(refTable))) {
    stop("refTable must contain stock, order and col.", call. = FALSE)
  }
  if (NROW(data) == 0L) {
    stop("There are no fleet-stock observations to plot.", call. = FALSE)
  }
  if (length(ncol) != 1L || !is.finite(ncol) || ncol < 1 || ncol != floor(ncol)) {
    stop("ncol must be a positive whole number.", call. = FALSE)
  }
  if (length(rowHeight) != 1L || !is.finite(rowHeight) || rowHeight <= 0) {
    stop("rowHeight must be a positive number.", call. = FALSE)
  }

  data <- as.data.frame(data)
  data$fleet <- as.character(data$fleet)
  data$stock <- as.character(data$stock)
  data$Limitation <- as.character(data$Limitation)

  if (anyNA(data$fleet) || anyNA(data$stock)) {
    stop("fleet and stock must not contain missing values.", call. = FALSE)
  }

  # Retain the original reference-table stock order and colour mapping.
  stkFill <- data.frame(stock = unique(data$stock))
  stkFill <- merge(x = stkFill, y = refTable, all.x = TRUE)
  stkFill <- stkFill[order(stkFill$order), , drop = FALSE]
  stocks <- as.character(stkFill$stock)

  if (anyDuplicated(stocks)) {
    stop("refTable must contain no more than one row per stock.", call. = FALSE)
  }

  stock_colours <- as.character(stkFill$col)
  missing_colour <- is.na(stock_colours) | !nzchar(stock_colours)
  stock_colours[missing_colour] <- "#BDBDBD"
  stkColors <- stats::setNames(stock_colours, stocks)
  stkGreys <- stats::setNames(
    grDevices::gray.colors(length(stocks), start = 0.65, end = 0.90),
    stocks
  )

  fleets <- unique(data$fleet)
  n_fleets <- length(fleets)
  n_rows <- ceiling(n_fleets / ncol)
  # Match the effective column count of the former subplot(..., nrows=...).
  n_cols <- ceiling(n_fleets / n_rows)
  inner_height <- rowHeight * n_rows

  # Highlight mode has only the two limitation entries and status quo.
  # Full-colour mode also includes one legend entry per stock.
  n_legend_items <- if (isTRUE(highlight)) {
    3L
  } else {
    length(stocks) + 3L
  }

  # Estimate the space needed for the horizontal legend.
  legend_rows <- max(1L, ceiling(n_legend_items / 6L))

  # Start the legend below the main title.
  legend_top_px <- 80

  # Reserve space for the title, legend rows and fleet headings.
  top_margin <- max(
    120,
    legend_top_px + 28 * legend_rows + 30
  )

  bottom_margin <- 180

  # Preserve the drawing height allocated to the subplots.
  fig_height <- inner_height + top_margin + bottom_margin

  # Split once, preserving the input fleet order.
  fleet_rows <- split(
    seq_len(nrow(data)),
    factor(data$fleet, levels = fleets),
    drop = TRUE
  )

  limitation_names <- c(
    most = "Most limiting stock",
    least = "Least limiting stock"
  )
  limitation_colours <- c(most = "red", least = "green")
  limitation_symbols <- c(most = "x", least = "circle-open")
  legend_shown_stocks <- stats::setNames(rep(FALSE, length(stocks)), stocks)
  legend_shown_lim <- c(most = FALSE, least = FALSE)
  legend_shown_sq <- FALSE

  # In highlight mode: one base-bar trace, up to two outline traces,
  # two marker traces and one status-quo trace per fleet.
  max_traces <- n_fleets * (if (isTRUE(highlight)) 6L else length(stocks) + 5L)
  traces <- vector("list", max_traces)
  trace_count <- 0L
  append_trace <- function(trace) {
    trace_count <<- trace_count + 1L
    traces[[trace_count]] <<- trace
  }

  axis_ref <- function(axis, index) {
    paste0(axis, if (index == 1L) "" else as.character(index))
  }
  axis_name <- function(axis, index) {
    paste0(axis, "axis", if (index == 1L) "" else as.character(index))
  }

  # Use the same spacing as the previous subplot layout. The caps only
  # protect unusually small row heights or very large column counts.
  horizontal_margin <- min(0.02, 0.2 / n_cols)
  vertical_margin <- min(20 / inner_height, 0.2 / n_rows)
  x_domains <- lapply(seq_len(n_cols), function(column) {
    c(
      (column - 1) / n_cols + if (column == 1L) 0 else horizontal_margin,
      column / n_cols - if (column == n_cols) 0 else horizontal_margin
    )
  })

  figure_layout <- list(
    height = fig_height,

    # Main plot title
    title = list(
      text = title,
      x = 0.5,
      xref = "container",
      xanchor = "center",
      y = 1,
      yref = "container",
      yanchor = "top",
      pad = list(t = 30),
      font = list(size = 20)
    ),
    margin = list(
      t = top_margin,
      b = bottom_margin,
      r = 90
    ),
    barmode = "overlay",
    hovermode = "closest",
    legend = list(
      orientation = "h",
      x = 0.5,
      xanchor = "center",

      # Position the top of the legend 80 pixels below the figure's top.
      y = 1 - legend_top_px / fig_height,
      yref = "container",
      yanchor = "top",

      # Remove the extra spacing between stock legend groups.
      tracegroupgap = 0,
      font = list(size = 12)
    )
  )

  # One shared categorical x-axis per column. Anchor it to the bottom
  # occupied panel, including when the last row is incomplete.
  for (column in seq_len(n_cols)) {
    bottom_panel <- max(seq.int(column, n_fleets, by = n_cols))
    figure_layout[[axis_name("x", column)]] <- list(
      domain = x_domains[[column]],
      anchor = axis_ref("y", bottom_panel),
      type = "category",
      categoryorder = "array",
      categoryarray = stocks,
      tickangle = 45,
      automargin = TRUE,
      layer = "below traces",
      title = list(text = "")
    )
  }

  annotations <- vector("list", n_fleets)

  for (i in seq_along(fleets)) {
    fleet <- fleets[[i]]
    fleet_data <- data[fleet_rows[[i]], , drop = FALSE]
    sq_effort <- fleet_data$sqEffort[[1L]]

    # Keep stock order and the original first-status-per-fleet-stock rule.
    fleet_data <- fleet_data[
      order(match(fleet_data$stock, stocks)), ,
      drop = FALSE
    ]
    first_stock_row <- match(fleet_data$stock, fleet_data$stock)
    limitation <- fleet_data$Limitation[first_stock_row]
    is_limiting <- limitation %in% names(limitation_names)
    bar_colours <- unname(stkColors[fleet_data$stock])
    if (isTRUE(highlight)) {
      bar_colours[!is_limiting] <- unname(stkGreys[fleet_data$stock[!is_limiting]])
    }

    row <- (i - 1L) %/% n_cols + 1L
    column <- (i - 1L) %% n_cols + 1L
    xref <- axis_ref("x", column)
    yref <- axis_ref("y", i)
    y_domain <- c(
      1 - row / n_rows + if (row == n_rows) 0 else vertical_margin,
      1 - (row - 1) / n_rows - if (row == 1L) 0 else vertical_margin
    )

    bar_hover <- paste0(
      "<b>Stock:</b> %{x}<br>",
      "<b>Effort:</b> %{y:.2f}<br>",
      "<b>Fleet:</b> ", fleet, "<extra></extra>"
    )

    if (isTRUE(highlight)) {
      append_trace(list(
        type = "bar",
        x = fleet_data$stock,
        y = fleet_data$quotaEffort,
        xaxis = xref, yaxis = yref,
        name = "Stock effort",
        width = 1,
        marker = list(color = bar_colours, line = list(width = 0)),
        showlegend = FALSE,
        hovertemplate = bar_hover
      ))
    } else {
      # Full-colour mode retains a trace per stock so its existing legend
      # can still toggle that stock across all fleet panels.
      for (stock in unique(fleet_data$stock)) {
        stock_rows <- which(fleet_data$stock == stock)
        append_trace(list(
          type = "bar",
          x = fleet_data$stock[stock_rows],
          y = fleet_data$quotaEffort[stock_rows],
          xaxis = xref, yaxis = yref,
          name = stock,
          width = 1,
          legendgroup = paste0("stock_", stock),
          marker = list(color = unname(stkColors[[stock]]), line = list(width = 0)),
          showlegend = !legend_shown_stocks[[stock]],
          hovertemplate = bar_hover
        ))
        legend_shown_stocks[[stock]] <- TRUE
      }
    }

    # Retain separate outlines so the limitation legend still toggles
    # both the outlines and markers independently of the stock fills.
    for (lim_val in names(limitation_names)) {
      lim_rows <- which(limitation == lim_val)
      if (!length(lim_rows)) next

      append_trace(list(
        type = "bar",
        x = fleet_data$stock[lim_rows],
        y = fleet_data$quotaEffort[lim_rows],
        xaxis = xref, yaxis = yref,
        name = unname(limitation_names[[lim_val]]),
        width = 1,
        legendgroup = paste0("lim_", lim_val),
        marker = list(
          color = "rgba(0,0,0,0)",
          line = list(
            color = unname(limitation_colours[[lim_val]]),
            width = linewidthLimitation
          )
        ),
        showlegend = FALSE,
        hovertemplate = paste0(
          "<b>Stock:</b> %{x}<br><b>Effort:</b> %{y:.2f}<br>",
          "<b>Limitation:</b> ", lim_val, "<br>",
          "<b>Fleet:</b> ", fleet, "<extra></extra>"
        )
      ))
    }

    if (is.finite(sq_effort)) {
      append_trace(list(
        type = "scatter", mode = "lines",
        x = stocks,
        y = rep(sq_effort, length(stocks)),
        xaxis = xref, yaxis = yref,
        name = "Status quo effort",
        legendgroup = "sq",
        legendrank = 3,
        line = list(dash = "dash", color = "black"),
        showlegend = !legend_shown_sq,
        hovertemplate = paste0(
          "Status quo effort: ", sq_effort,
          "<br>Fleet: ", fleet, "<extra></extra>"
        )
      ))
      legend_shown_sq <- TRUE
    }

    # Draw hoverable markers last. Zero effort remains a real zero.
    for (lim_val in names(limitation_names)) {
      marker_rows <- which(
        limitation == lim_val & is.finite(fleet_data$quotaEffort)
      )
      if (!length(marker_rows)) next

      append_trace(list(
        type = "scatter", mode = "markers",
        x = fleet_data$stock[marker_rows],
        y = fleet_data$quotaEffort[marker_rows],
        xaxis = xref, yaxis = yref,
        name = unname(limitation_names[[lim_val]]),
        legendgroup = paste0("lim_", lim_val),
        legendrank = if (lim_val == "most") 1 else 2,
        showlegend = !legend_shown_lim[[lim_val]],
        cliponaxis = FALSE,
        hoveron = "points",
        marker = list(
          symbol = unname(limitation_symbols[[lim_val]]),
          size = limitationMarkerSize,
          color = unname(limitation_colours[[lim_val]]),
          opacity = 1,
          line = list(color = "white", width = 1.5)
        ),
        hovertemplate = paste0(
          "<b>Stock:</b> %{x}<br><b>Effort:</b> %{y:.2f}<br>",
          "<b>Limitation:</b> ", lim_val, "<br>",
          "<b>Fleet:</b> ", fleet, "<extra></extra>"
        )
      ))
      legend_shown_lim[[lim_val]] <- TRUE
    }

    effort_values <- c(0, fleet_data$quotaEffort, sq_effort)
    effort_values <- effort_values[is.finite(effort_values)]
    y_limits <- range(effort_values)
    y_span <- diff(y_limits)
    if (y_span == 0) y_span <- 1

    figure_layout[[axis_name("y", i)]] <- list(
      domain = y_domain,
      anchor = xref,
      type = "linear",
      automargin = TRUE,
      range = c(y_limits[1] - 0.10 * y_span, y_limits[2] + 0.15 * y_span),
      zeroline = TRUE,
      zerolinecolor = "#B0B0B0",
      zerolinewidth = 1,
      layer = "below traces",
      title = list(text = "")
    )

    annotations[[i]] <- list(
      x = mean(x_domains[[column]]),
      y = y_domain[2] + 0.05 * diff(y_domain),
      xref = "paper", yref = "paper",
      text = fleet,
      xanchor = "center", yanchor = "bottom",
      showarrow = FALSE,
      font = list(size = 16)
    )
  }

  annotations <- c(annotations, list(
    list(
      text = ylab,
      x = -0.05, y = 0.5,
      xref = "paper", yref = "paper",
      showarrow = FALSE,
      xanchor = "center", yanchor = "middle",
      textangle = -90,
      font = list(size = 16)
    ),
    list(
      text = xlab,
      x = 0.5, y = 0, yshift = -85,
      xref = "paper", yref = "paper",
      showarrow = FALSE,
      xanchor = "center", yanchor = "top",
      font = list(size = 16)
    )
  ))

  if (!is.null(source_note)) {
    annotations <- c(annotations, list(list(
      text = source_note,
      x = 1, y = 0, yshift = -115,
      xref = "paper", yref = "paper",
      showarrow = FALSE,
      xanchor = "right", yanchor = "top",
      align = "right",
      font = list(size = 10, color = "#707070")
    )))
  }

  figure_layout$annotations <- annotations
  figure_spec <- list(
    data = traces[seq_len(trace_count)],
    layout = figure_layout,
    source = "A"
  )

  # Public low-level constructor: no per-fleet plotly_build()/subplot() calls.
  # Build once here so the timing includes R-side validation and defaults,
  # instead of just moving that work to the later widget render.
  fig <- plotly::config(plotly::as_widget(figure_spec))
  fig <- plotly::plotly_build(fig)



  return(fig)
}

#############################################################################



#' Catch composition by stock (directly assembled Plotly figure)
#'
#' Stacked bars showing the contribution of each stock to the selected
#' variable, grouped by the `selectors` columns and optionally split into
#' facets by `divider`. `area` (from the part of `metier` after the `.`) and
#' `country` (the part of `fleet` before the first `_`) are derived and can be
#' used in `filters`, `selectors` and `divider`.
#'
#' @param data data.frame with columns `metier`, `fleet`, `stock` and `yvar`.
#' @param refTable data.frame with columns `stock`, `col` and `order`.
#' @param filters named list of values to keep, one element per column.
#' @param selectors character vector of columns pasted together to form the
#'   x-axis categories.
#' @param divider `NULL` or one column name used to facet the plot.
#' @param yvar character. Name of the numeric column to sum.
#' @param label_wrap integer. Width at which x-axis labels are wrapped.
#' @param facet_ncol positive integer. Number of facet columns.
#' @param min_height numeric. Minimum figure height in pixels.
#' @param row_height numeric. Height per category row in pixels.
#' @param source_note character or `NULL`. Note shown below the plot.
#' @param x_label_angle numeric. Rotation of the x-axis labels in degrees.
#' @param relative logical. Show proportions instead of absolute values.
#'
#' @return A plotly object. Stops with an error if no data remain after
#'   filtering or no positive values are left to plot.
#'
#' @noRd
plot_catchComp_plotly_v3 <- function(
    data,
    refTable,
    filters = NULL,
    selectors = "metier",
    divider = NULL,
    yvar = "landings",
    label_wrap = 18,
    facet_ncol = 3,
    min_height = 200,
    row_height = 15,
    source_note = NULL,
    x_label_angle = 45,
    relative = FALSE
) {
  # plot_started <- proc.time()[["elapsed"]]
  
  if (length(divider) > 1L) {
    stop("Only 1 variable can be provided as a divider.", call. = FALSE)
  }
  if (length(divider) == 0L || identical(divider, "")) divider <- NULL
  if (!is.logical(relative) || length(relative) != 1L || is.na(relative)) {
    stop("'relative' must be TRUE or FALSE.", call. = FALSE)
  }
  if (!is.numeric(facet_ncol) || length(facet_ncol) != 1L ||
      !is.finite(facet_ncol) || facet_ncol < 1 || facet_ncol != floor(facet_ncol)) {
    stop("'facet_ncol' must be a positive whole number.", call. = FALSE)
  }
  if (!is.numeric(min_height) || length(min_height) != 1L ||
      !is.finite(min_height) || min_height <= 0) {
    stop("'min_height' must be a positive number.", call. = FALSE)
  }
  if (!is.numeric(x_label_angle) || length(x_label_angle) != 1L ||
      !is.finite(x_label_angle)) {
    stop("'x_label_angle' must be a finite number.", call. = FALSE)
  }
  if (!is.character(selectors) || !length(selectors) || anyNA(selectors)) {
    stop("'selectors' must contain at least one column name.", call. = FALSE)
  }
  if (!is.null(divider) && (!is.character(divider) || is.na(divider))) {
    stop("'divider' must be NULL or one column name.", call. = FALSE)
  }
  if (!is.character(yvar) || length(yvar) != 1L || is.na(yvar)) {
    stop("'yvar' must be one column name.", call. = FALSE)
  }

  # -------------------------------------------------------------------------
  # Prepare and filter data: retain the original derivation rules.
  # -------------------------------------------------------------------------
  data <- as.data.frame(data)
  required <- c("metier", "fleet", "stock", yvar)
  missing_columns <- setdiff(required, names(data))
  if (length(missing_columns)) {
    stop("Missing data columns: ", paste(missing_columns, collapse = ", "),
         call. = FALSE)
  }
  if (!is.numeric(data[[yvar]])) {
    stop("The column selected by 'yvar' must be numeric.", call. = FALSE)
  }

  pieces <- strsplit(as.character(data$metier), ".", fixed = TRUE)
  data$area <- vapply(
    pieces, function(x) if (length(x) == 2L) x[2L] else NA_character_,
    character(1)
  )
  data$country <- sub("_.*$", "", as.character(data$fleet))
  data$area[is.na(data$area)] <- "notSpecified"

  if (!is.null(filters) && length(filters)) {
    if (is.null(names(filters)) || anyNA(names(filters)) ||
        any(!nzchar(names(filters)))) {
      stop("'filters' must have column names.", call. = FALSE)
    }
  }
  missing_columns <- setdiff(c(selectors, divider, names(filters)), names(data))
  if (length(missing_columns)) {
    stop("Unknown selector, divider or filter columns: ",
         paste(missing_columns, collapse = ", "), call. = FALSE)
  }
  if (!is.null(filters)) {
    for (variable in names(filters)) {
      data <- data[data[[variable]] %in% filters[[variable]], , drop = FALSE]
    }
  }
  if (!nrow(data)) stop("No data remain after filtering.", call. = FALSE)

  data$label <- apply(data[, selectors, drop = FALSE], 1L, paste, collapse = "_")
  data$label <- stringr::str_wrap(
    data$label, width = label_wrap, whitespace_only = FALSE
  )

  # Save chronological order while the unaggregated year column is available.
  sort_by_year <- "year" %in% selectors && "year" %in% names(data)
  if (sort_by_year) {
    year_key <- dplyr::distinct(data, .data$label, .data$year)
    year_key$year_number <- suppressWarnings(
      as.numeric(as.character(year_key$year))
    )
    year_key <- dplyr::arrange(year_key, .data$year_number, .data$label)
    year_label_order <- unique(year_key$label)
  }

  group_vars <- unique(c("label", "stock", divider))
  data <- dplyr::group_by(data, dplyr::across(dplyr::all_of(group_vars)))
  data <- dplyr::summarise(
    data, VAR = sum(.data[[yvar]], na.rm = TRUE), .groups = "drop"
  )
  data <- dplyr::filter(data, !is.na(.data$stock), .data$VAR > 0)
  if (!nrow(data)) stop("No positive values remain to plot.", call. = FALSE)
  if (any(!is.finite(data$VAR))) {
    stop("Aggregated values must be finite.", call. = FALSE)
  }
  data$stock <- as.character(data$stock)

  # -------------------------------------------------------------------------
  # Stock colours and global category ordering.
  # -------------------------------------------------------------------------
  required_ref <- c("stock", "col", "order")
  if (!all(required_ref %in% names(refTable))) {
    stop("'refTable' must contain stock, col and order.", call. = FALSE)
  }
  reference <- as.data.frame(refTable)[, required_ref, drop = FALSE]
  reference$stock <- as.character(reference$stock)
  reference <- unique(reference[reference$stock %in% data$stock, , drop = FALSE])
  if (anyDuplicated(reference$stock)) {
    stop("'refTable' contains conflicting entries for the same stock.",
         call. = FALSE)
  }
  stock_key <- dplyr::left_join(
    dplyr::distinct(data, .data$stock), reference, by = "stock"
  )
  stock_key <- dplyr::arrange(stock_key, .data$order)
  stocks <- stock_key$stock

  # Convert R colour names to CSS colours, preserving the ggplot palette.
  colours <- as.character(stock_key$col)
  colours[is.na(colours) | !nzchar(colours)] <- "grey50"
  rgba <- grDevices::col2rgb(colours, alpha = TRUE)
  stock_colours <- sprintf(
    "rgba(%d,%d,%d,%.4f)", rgba[1L, ], rgba[2L, ], rgba[3L, ], rgba[4L, ] / 255
  )

  if (sort_by_year) {
    label_order <- year_label_order[year_label_order %in% data$label]
  } else {
    label_totals <- dplyr::group_by(data, .data$label)
    label_totals <- dplyr::summarise(
      label_totals, total = sum(.data$VAR), .groups = "drop"
    )
    label_totals <- dplyr::arrange(label_totals, .data$total)
    label_order <- label_totals$label
  }
  data$label <- factor(data$label, levels = label_order)
  data$stock <- factor(data$stock, levels = stocks)
  data$.stock_id <- as.integer(data$stock)

  # Factor dividers follow factor levels; other dividers sort naturally.
  # match() retains an NA facet instead of silently dropping its observations.
  if (is.null(divider)) {
    facet_values <- ""
    data$.facet_id <- 1L
  } else {
    facet_values <- sort(unique(data[[divider]]), na.last = TRUE)
    data$.facet_id <- match(data[[divider]], facet_values)
  }
  facet_titles <- as.character(facet_values)
  facet_titles[is.na(facet_titles)] <- "NA"
  n_facets <- length(facet_values)
  n_cols <- min(facet_ncol, n_facets)
  n_rows <- ceiling(n_facets / n_cols)

  # Match ggplot's stack order and fixed positions when legend items are hidden.
  # Relative shares are calculated separately for every facet and x label.
  data <- dplyr::arrange(
    data, .data$.facet_id, .data$label, dplyr::desc(.data$.stock_id)
  )
  data <- dplyr::group_by(data, .data$.facet_id, .data$label)
  data <- dplyr::mutate(
    data,
    .total = sum(.data$VAR),
    .height = if (relative) .data$VAR / .data$.total else .data$VAR,
    .base = cumsum(.data$.height) - .data$.height
  )
  data <- dplyr::ungroup(data)

  # -------------------------------------------------------------------------
  # Panel dimensions. Every panel has its own visible x-axis labels.
  # -------------------------------------------------------------------------
  # row_height = 15 remains unused for compatibility with the old signature.
  facet_row_height <- 150
  tick_font_size <- 12
  angle_radians <- x_label_angle * pi / 180
  label_lines <- strsplit(as.character(label_order), "\n", fixed = TRUE)
  label_depth <- ceiling(max(vapply(label_lines, function(lines) {
    longest_line <- max(nchar(lines, type = "width"), 1L)
    abs(sin(angle_radians)) * longest_line * tick_font_size * 0.6 +
      abs(cos(angle_radians)) * length(lines) * tick_font_size * 1.2
  }, numeric(1)))) + 8

  # The gap includes upper-panel tick labels and the next panel's title.
  vertical_gap <- max(70, label_depth + 30)
  horizontal_gap <- min(0.07, 0.5 / n_cols)
  legend_rows <- max(1L, ceiling(length(stocks) / 4L))
  top_margin <- max(75, 35 + 23 * legend_rows)
  has_source_note <- !is.null(source_note) && length(source_note) == 1L &&
    !is.na(source_note) && nzchar(source_note)
  source_shift <- max(100, label_depth + 24)
  bottom_margin <- max(150, label_depth + 25)
  if (has_source_note) {
    note_lines <- strsplit(source_note, "<br\\s*/?>|\n", perl = TRUE)[[1L]]
    bottom_margin <- max(bottom_margin, source_shift + 13 * length(note_lines) + 15)
  }

  fig_height <- ceiling(max(
    min_height,
    top_margin + bottom_margin + n_rows * facet_row_height +
      (n_rows - 1L) * vertical_gap
  ))
  inner_height <- fig_height - top_margin - bottom_margin
  panel_height <- (inner_height - (n_rows - 1L) * vertical_gap) / n_rows
  panel_width <- (1 - (n_cols - 1L) * horizontal_gap) / n_cols

  axis_ref <- function(axis, index) {
    paste0(axis, if (index == 1L) "" else index)
  }
  axis_name <- function(axis, index) {
    paste0(axis, "axis", if (index == 1L) "" else index)
  }
  html_text <- function(x) {
    gsub("\n", "<br>", as.character(htmltools::htmlEscape(as.character(x))), fixed = TRUE)
  }

  y_axis_title <- if (relative) {
    "Share of landings composition"
  } else {
    paste0(tools::toTitleCase(gsub("_", " ", yvar)), " (Tonnes)")
  }
  figure_layout <- list(
    # This is the raw Plotly specification, not a call to layout(height = ...).
    # as_widget() uses this height for both the widget and the Plotly figure.
    height = fig_height,
    autosize = TRUE,
    barmode = "overlay",
    showlegend = TRUE,
    paper_bgcolor = "white",
    plot_bgcolor = "white",
    margin = list(l = 130, r = 50, t = top_margin, b = bottom_margin),
    legend = list(
      orientation = "h",
      x = 0,
      y = 1 + 35 / inner_height,
      xanchor = "left",
      yanchor = "bottom",
      title = list(text = "Stock:"),
      traceorder = "normal",
      font = list(size = 12)
    )
  )

  facet_rows <- split(seq_len(nrow(data)), data$.facet_id)
  traces <- vector("list", n_facets * length(stocks))
  annotations <- list()
  trace_count <- 0L
  legend_shown <- rep(FALSE, length(stocks))

  # -------------------------------------------------------------------------
  # One bar trace per stock and facet, containing all that stock's years.
  # -------------------------------------------------------------------------
  for (i in seq_len(n_facets)) {
    panel_data <- data[facet_rows[[as.character(i)]], , drop = FALSE]
    panel_labels <- label_order[label_order %in% as.character(panel_data$label)]
    panel_data$.x <- match(as.character(panel_data$label), panel_labels)
    n_labels <- length(panel_labels)

    row <- (i - 1L) %/% n_cols + 1L
    column <- (i - 1L) %% n_cols + 1L
    x_left <- (column - 1L) * (panel_width + horizontal_gap)
    x_domain <- pmax(0, pmin(1, c(x_left, x_left + panel_width)))
    y_top <- 1 - (row - 1L) * (panel_height + vertical_gap) / inner_height
    y_domain <- pmax(0, pmin(1, c(y_top - panel_height / inner_height, y_top)))
    xref <- axis_ref("x", i)
    yref <- axis_ref("y", i)

    # A separate, labelled x-axis for EVERY subplot, including upper rows.
    figure_layout[[axis_name("x", i)]] <- list(
      domain = x_domain,
      anchor = yref,
      type = "linear",
      range = c(0.4, n_labels + 0.6),
      tickmode = "array",
      tickvals = seq_len(n_labels),
      ticktext = html_text(panel_labels),
      showticklabels = TRUE,
      # ggplot and Plotly use opposite signs for the tick-label angle.
      tickangle = -x_label_angle,
      tickfont = list(size = tick_font_size),
      title = list(text = ""),
      showgrid = FALSE,
      zeroline = FALSE,
      showline = TRUE,
      mirror = TRUE,
      linecolor = "#707070",
      linewidth = 0.5,
      ticks = "outside",
      ticklen = 3
    )

    max_y <- if (relative) 1.02 else max(panel_data$.total) * 1.04
    y_axis <- list(
      domain = y_domain,
      anchor = xref,
      type = "linear",
      range = c(0, max_y),
      title = list(text = ""),
      showticklabels = TRUE,
      tickfont = list(size = tick_font_size),
      showgrid = TRUE,
      gridcolor = "#e8e8e8",
      gridwidth = 1,
      zeroline = FALSE,
      showline = TRUE,
      mirror = TRUE,
      linecolor = "#707070",
      linewidth = 0.5,
      ticks = "outside",
      ticklen = 3
    )
    if (relative) {
      y_axis$tickmode <- "array"
      y_axis$tickvals <- seq(0, 1, by = 0.25)
      y_axis$tickformat <- ".0%"
    } else {
      y_ticks <- pretty(c(0, max_y), n = 4)
      y_ticks <- y_ticks[y_ticks >= 0 & y_ticks <= max_y]
      y_axis$tickmode <- "array"
      y_axis$tickvals <- y_ticks
      y_axis$ticktext <- scales::label_number(big.mark = "")(y_ticks)
    }
    figure_layout[[axis_name("y", i)]] <- y_axis

    if (!is.null(divider)) {
      annotations[[length(annotations) + 1L]] <- list(
        text = paste0("<b>", html_text(facet_titles[[i]]), "</b>"),
        x = mean(x_domain), y = y_top, yshift = 6,
        xref = "paper", yref = "paper",
        xanchor = "center", yanchor = "bottom",
        showarrow = FALSE,
        font = list(size = 13)
      )
    }

    stock_rows <- split(seq_len(nrow(panel_data)), panel_data$.stock_id)
    for (stock_id in sort(unique(panel_data$.stock_id))) {
      stock_data <- panel_data[stock_rows[[as.character(stock_id)]], , drop = FALSE]
      trace_count <- trace_count + 1L
      traces[[trace_count]] <- list(
        type = "bar",
        orientation = "v",
        x = stock_data$.x,
        y = stock_data$.height,
        base = stock_data$.base,
        width = 0.85,
        xaxis = xref,
        yaxis = yref,
        name = html_text(stocks[[stock_id]]),
        legendgroup = paste0("stock_", stock_id),
        legendrank = stock_id,
        showlegend = !legend_shown[[stock_id]],
        marker = list(
          color = stock_colours[[stock_id]],
          line = list(color = stock_colours[[stock_id]], width = 0.5)
        ),
        text = paste0(
          "Label: ", html_text(stock_data$label),
          "<br>Stock: ", html_text(stock_data$stock),
          "<br>", html_text(yvar), ": ", round(stock_data$VAR, 2)
        ),
        textposition = "none",
        hovertemplate = "%{text}<extra></extra>"
      )
      legend_shown[[stock_id]] <- TRUE
    }
  }

  annotations[[length(annotations) + 1L]] <- list(
    text = y_axis_title,
    x = 0, xshift = -105, y = 0.5,
    xref = "paper", yref = "paper",
    xanchor = "center", yanchor = "middle",
    showarrow = FALSE, textangle = -90,
    font = list(size = 14)
  )
  if (has_source_note) {
    annotations[[length(annotations) + 1L]] <- list(
      text = source_note,
      x = 1, y = 0, yshift = -source_shift,
      xref = "paper", yref = "paper",
      xanchor = "right", yanchor = "top",
      showarrow = FALSE, align = "right",
      font = list(size = 10, color = "#707070")
    )
  }
  figure_layout$annotations <- annotations
  figure_spec <- list(
    data = traces[seq_len(trace_count)],
    layout = figure_layout,
    source = "A"
  )

  # Same construction as the optimized effort and catch-scenario functions.
  fig <- plotly::config(plotly::as_widget(figure_spec))
  fig <- plotly::plotly_build(fig)

  # message(sprintf(
  #   "Composition function: %.2f seconds; %d panels; %d traces",
  #   proc.time()[["elapsed"]] - plot_started, n_facets, trace_count
  # ))
  fig
}



#' Average landings over the last years available in the data
#'
#' Keeps the last `n_years` distinct values of `year_var`, sums `value_var`
#' within each year for every combination of `group_vars`, and then averages
#' those yearly totals across the selected years. A combination with no
#' records in one of the selected years counts as 0 for that year.
#'
#' @param data data.frame containing `group_vars`, `year_var` and `value_var`.
#' @param group_vars character vector of grouping variables to keep.
#' @param year_var character. Name of the year column.
#' @param value_var character. Name of the value column.
#' @param n_years integer. Number of most recent years to average over.
#'
#' @return data.frame with `group_vars`, the averaged `value_var`, and an
#'   attribute `"years"` listing the years that were used.
#'
#' @noRd
average_last_years <- function(
    data,
    group_vars,
    year_var = "year",
    value_var = "value",
    n_years = 3) {

  missing_vars <- setdiff(c(group_vars, year_var, value_var), names(data))

  if (length(missing_vars) > 0) {
    stop(
      paste(
        "Missing required variables in data:",
        paste(missing_vars, collapse = ", ")
      )
    )
  }

  yrs <- unique(data[[year_var]])
  yrs <- yrs[!is.na(yrs)]

  # Sort numerically when the years can be read as numbers
  yrs_num <- suppressWarnings(as.numeric(as.character(yrs)))
  yrs <- if (!anyNA(yrs_num)) yrs[order(yrs_num)] else sort(yrs)

  yrs <- utils::tail(yrs, n_years)

  dat <- data[data[[year_var]] %in% yrs, , drop = FALSE]
  dat[[value_var]] <- as.numeric(dat[[value_var]])

  out <- dat %>%
    dplyr::group_by(dplyr::across(dplyr::all_of(c(group_vars, year_var)))) %>%
    dplyr::summarise(
      .total = sum(.data[[value_var]], na.rm = TRUE),
      .groups = "drop"
    ) %>%
    dplyr::group_by(dplyr::across(dplyr::all_of(group_vars))) %>%
    dplyr::summarise(
      .avg = sum(.total, na.rm = TRUE) / length(yrs),
      .groups = "drop"
    )

  names(out)[names(out) == ".avg"] <- value_var

  attr(out, "years") <- yrs

  out
}


#' Interactive alluvial plot
#'
#' @param data data.frame containing grouping variables and a `value` column.
#' @param refTable data.frame containing fill-variable lookup information,
#'   including `col` and `order`.
#' @param group_vars vector of variable names defining the alluvial axes.
#' @param fill_var character. Variable used to colour the flows.
#' @param group_labs labels for the alluvial axes.
#' @param text_repel retained for compatibility with plot_alluvial().
#' @param text_size text size.
#' @param mult_x retained for compatibility with plot_alluvial().
#' @param nudge_x retained for compatibility with plot_alluvial().
#' @param stratum_width approximate node width.
#' @param stratum_col colour for strata not corresponding to fill_var.
#' @param xlab x-axis label.
#' @param ylab value label used in hover text.
#' @param fillLegendTitle legend title.
#' @param addLegend logical. Add colour legend.
#' @param plotTitle plot title.
#' @param source_note optional data-source citation shown bottom-right.
#' @param year_var optional character. Name of a year column in `data`. When
#'   given, the plot shows the average of the last `n_years` years available
#'   in `data` (see [average_last_years()]) instead of the values as supplied.
#' @param n_years integer. Number of most recent years to average over when
#'   `year_var` is given.
#'
#' @details Stock nodes use fully opaque reference colours. Links share one
#'   baseline opacity. Hovering a stock highlights all links for that stock;
#'   hovering another node highlights its adjacent links; hovering a link
#'   highlights that link. Unrelated links fade while a hover is active.
#'   Hover styling is applied in the browser without rebuilding the plot.
#'
#' @return plotly object
#'
#' @export
plot_alluvial_plotly <- function(
    data,
    refTable,
    group_vars = c("fleet", "metier", "stock"),
    fill_var = "stock",
    group_labs = NULL,
    text_repel = FALSE,
    text_size = 11,
    mult_x = c(0.1, 0.1),
    nudge_x = 1/3,
    stratum_width = 1/3,
    stratum_col = "white",
    xlab = NULL,
    ylab = "Landings [t]",
    fillLegendTitle = "Stock",
    addLegend = TRUE,
    plotTitle = NULL,
    source_note = NULL,
    year_var = NULL,
    n_years = 3) {

  # ------------------------------------------------------------------
  # Checks
  # ------------------------------------------------------------------

  if (length(fill_var) != 1) {
    stop("fill_var must contain exactly one variable name")
  }

  if (!fill_var %in% names(refTable)) {
    stop("fill_var must be variable in refTable")
  }

  # Consistent opacity settings; these are internal styling constants.
  link_base_opacity <- 0.50
  link_focus_opacity <- 1.00
  link_dim_opacity <- 0.08

  # ------------------------------------------------------------------
  # Average over the last n_years available in the data
  # ------------------------------------------------------------------

  if (!is.null(year_var)) {
    data <- average_last_years(
      data = data,
      group_vars = unique(c(group_vars, fill_var)),
      year_var = year_var,
      value_var = "value",
      n_years = n_years
    )
  }

required_vars <- c(group_vars, fill_var, "value")
  missing_vars <- setdiff(required_vars, names(data))

  if (length(missing_vars) > 0) {
    stop(
      paste(
        "Missing required variables in data:",
        paste(missing_vars, collapse = ", ")
      )
    )
  }

  if (is.null(group_labs)) group_labs <- group_vars

  if (length(group_labs) != length(group_vars)) {
    stop("group_labs must have the same length as group_vars")
  }

  if (length(group_vars) < 2) {
    stop("group_vars must contain at least two variables")
  }


  # ------------------------------------------------------------------
  # Colour lookup - same basic logic as plot_alluvial()
  # ------------------------------------------------------------------

  palFill <- data.frame(
    tmp = unique(as.character(data[[fill_var]])),
    stringsAsFactors = FALSE
  )

  names(palFill) <- fill_var

  palFill <- merge(
    x = palFill,
    y = refTable,
    by = fill_var,
    all.x = TRUE
  )

  if ("order" %in% names(palFill)) {
    palFill <- palFill[order(palFill$order), , drop = FALSE]
  }

  # Normalize the palette once so nodes, links and legend share the same RGB.
  # Alpha is assigned separately below; stock nodes stay fully opaque.
  palColors <- as.character(palFill$col)
  palColors[is.na(palColors) | !nzchar(palColors)] <- "#BDBDBD"
  palette_rgb <- grDevices::col2rgb(palColors)
  palColors <- grDevices::rgb(
    palette_rgb[1L, ], palette_rgb[2L, ], palette_rgb[3L, ],
    maxColorValue = 255
  )
  names(palColors) <- as.character(palFill[[fill_var]])
  palFill$col <- unname(palColors)


  # ------------------------------------------------------------------
  # Clean data
  # ------------------------------------------------------------------

  dat <- data
  # Sankey link weights represent landings in tonnes
  dat$value <- as.numeric(dat$value)

  dat <- dat[
    !is.na(dat$value) &
      dat$value > 0,
    ,
    drop = FALSE
  ]

  for (v in group_vars) {
    dat[[v]] <- as.character(dat[[v]])
  }

  dat[[fill_var]] <- as.character(dat[[fill_var]])


  # ------------------------------------------------------------------
  # Create unique node IDs
  #
  # Important: "BE" under Fleet and "BE" under another axis must be
  # treated as different nodes.
  # ------------------------------------------------------------------

  node_tables <- lapply(seq_along(group_vars), function(i) {
    var <- group_vars[i]

    vals <- unique(dat[[var]])

    data.frame(
      axis_no = i,
      variable = var,
      label = vals,
      node_id = paste(i, vals, sep = "__"),
      stringsAsFactors = FALSE
    )
  })

  nodes <- dplyr::bind_rows(node_tables)

  nodes$index <- seq_len(nrow(nodes)) - 1


  # ------------------------------------------------------------------
  # Node colours
  #
  # Only the axis corresponding to fill_var receives stock colours.
  # Other strata retain stratum_col, matching the original intention.
  # ------------------------------------------------------------------

  nodes$color <- stratum_col

  fill_axis <- which(group_vars == fill_var)

  if (length(fill_axis) > 0) {
    idx <- nodes$axis_no %in% fill_axis

    matched_col <- palColors[nodes$label[idx]]

    nodes$color[idx] <- ifelse(
      is.na(matched_col),
      stratum_col,
      matched_col
    )
  }


  # ------------------------------------------------------------------
  # Node totals for hover
  # ------------------------------------------------------------------

  node_totals <- lapply(seq_along(group_vars), function(i) {
    var <- group_vars[i]

    tmp <- dat %>%
      dplyr::group_by(.data[[var]]) %>%
      dplyr::summarise(
        total = sum(value, na.rm = TRUE),
        .groups = "drop"
      )

    names(tmp)[1] <- "label"

    tmp$axis_no <- i
    tmp
  }) %>%
    dplyr::bind_rows()

  nodes <- nodes %>%
    dplyr::left_join(
      node_totals,
      by = c("axis_no", "label")
    )


  # ------------------------------------------------------------------
# Build links between every pair of adjacent axes
# ------------------------------------------------------------------

link_list <- vector("list", length(group_vars) - 1)

for (i in seq_len(length(group_vars) - 1)) {

  left_var  <- group_vars[i]
  right_var <- group_vars[i + 1]

  # Avoid duplicate grouping variables when fill_var is also
  # one of the two axes (e.g. stock -> stock).
  vars_to_group <- unique(c(left_var, right_var, fill_var))

  links <- dat %>%
    dplyr::group_by(dplyr::across(dplyr::all_of(vars_to_group))) %>%
    dplyr::summarise(
      value = sum(value, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    dplyr::transmute(
      source_label = as.character(.data[[left_var]]),
      target_label = as.character(.data[[right_var]]),
      fill_value = as.character(.data[[fill_var]]),
      value = value
    )

  source_lookup <- nodes %>%
    dplyr::filter(axis_no == i) %>%
    dplyr::select(
      source_label = label,
      source = index
    )

  target_lookup <- nodes %>%
    dplyr::filter(axis_no == i + 1) %>%
    dplyr::select(
      target_label = label,
      target = index
    )

  links <- links %>%
    dplyr::left_join(source_lookup, by = "source_label") %>%
    dplyr::left_join(target_lookup, by = "target_label")

  links$source_var <- left_var
  links$target_var <- right_var

  link_list[[i]] <- links
}

links <- dplyr::bind_rows(link_list)


  # ------------------------------------------------------------------
  # Link colours
  # ------------------------------------------------------------------

  links$color <- palColors[
    as.character(links$fill_value)
  ]

  links$color[is.na(links$color)] <- "#BDBDBD"


  # Every link uses the same baseline alpha.
  hex_to_rgba <- function(cols, alpha = 1) {

    vapply(cols, function(col) {

      rgb <- grDevices::col2rgb(col)

      sprintf(
        "rgba(%d,%d,%d,%.2f)",
        rgb[1],
        rgb[2],
        rgb[3],
        alpha
      )

    }, character(1))
  }

  links$color_rgba <- unname(hex_to_rgba(
    links$color,
    alpha = link_base_opacity
  ))


  # ------------------------------------------------------------------
  # Hover text
  # ------------------------------------------------------------------

  # Axis names shown in the hover use group_labs (e.g. "Stock", not "stock")
  axis_lab <- function(var) group_labs[match(var, group_vars)]

  # Include the stock in fleet-to-metier tooltips even though the stock
  # appears on another axis. Only omit it when an endpoint already names it.
  fill_in_link <- links$source_var == fill_var | links$target_var == fill_var

  links$hover <- paste0(
    axis_lab(links$source_var), ": ", links$source_label,
    "<br>",
    axis_lab(links$target_var), ": ", links$target_label,
    "<br>",
    ifelse(
      fill_in_link,
      "",
      paste0(fillLegendTitle, ": ", links$fill_value, "<br>")
    ),
    ylab, ": ", format(
      round(links$value, 1),
      big.mark = ",",
      trim = TRUE
    )
  )

  nodes$hover <- paste0(
    axis_lab(nodes$variable), ": ", nodes$label,
    "<br>",
    ylab, ": ", format(
      round(nodes$total, 1),
      big.mark = ",",
      trim = TRUE
    )
  )


  # ------------------------------------------------------------------
  # Fixed x positions for each alluvial axis
  # ------------------------------------------------------------------

  axis_positions <- seq(
    0.02,
    0.98,
    length.out = length(group_vars)
  )

  nodes$x <- axis_positions[
    nodes$axis_no
  ]


  # ------------------------------------------------------------------
  # Create Plotly Sankey
  # ------------------------------------------------------------------

  p <- plotly::plot_ly(
    type = "sankey",
    arrangement = "snap",

    node = list(
      label = nodes$label,
      x = nodes$x,
      color = nodes$color,

      # Plotly thickness is in pixels, so this is only an
      # approximation of ggalluvial's stratum_width.
      thickness = max(
        10,
        round(30 * stratum_width / (1/3))
      ),

      pad = 10,

      line = list(
        color = "#808080",
        width = 0.5
      ),

      customdata = nodes$hover,
      hovertemplate = "%{customdata}<extra></extra>"
    ),

    link = list(
      source = links$source,
      target = links$target,
      value = links$value,
      color = links$color_rgba,
      customdata = links$hover,
      hovertemplate = "%{customdata}<extra></extra>"
    )
  )


  # ------------------------------------------------------------------
  # Axis labels
  # ------------------------------------------------------------------

  axis_annotations <- lapply(
    seq_along(group_vars),
    function(i) {

      list(
        x = axis_positions[i],
        y = 1.05,
        xref = "paper",
        yref = "paper",
        text = group_labs[i],
        showarrow = FALSE,
        xanchor = "center",
        font = list(
          size = text_size + 1
        )
      )
    }
  )


  # ------------------------------------------------------------------
  # Optional colour legend
  #
  # Sankey traces do not have a conventional categorical legend,
  # so we create a compact annotation-based one.
  # ------------------------------------------------------------------

  legend_annotations <- list()

  if (addLegend) {

    legend_data <- palFill[
      !is.na(palFill[[fill_var]]),
      ,
      drop = FALSE
    ]

    if (nrow(legend_data) > 0) {

      legend_annotations <- c(
        list(
          list(
            x = 1.03,
            y = 1,
            xref = "paper",
            yref = "paper",
            text = paste0(
              "<b>",
              fillLegendTitle,
              "</b>"
            ),
            showarrow = FALSE,
            xanchor = "left"
          )
        ),

        lapply(seq_len(nrow(legend_data)), function(i) {

          col <- legend_data$col[i]
          if (is.na(col)) col <- "#BDBDBD"

          list(
            x = 1.03,
            y = 1 - i * 0.045,
            xref = "paper",
            yref = "paper",
            text = paste0(
              "<span style='color:",
              col,
              "; font-size:18px;'>■</span> ",
              legend_data[[fill_var]][i]
            ),
            showarrow = FALSE,
            xanchor = "left",
            align = "left"
          )
        })
      )
    }
  }


  # ------------------------------------------------------------------
  # Layout
  # ------------------------------------------------------------------

  right_margin <- if (addLegend) 170 else 30

  source_annotation <- list(
    list(
      text = source_note,
      x = 1, y = -0.02,
      xref = "paper", yref = "paper",
      showarrow = FALSE,
      xanchor = "right",
      yanchor = "top",
      align = "right",
      font = list(size = 10, color = "#707070")
    )
  )

  p <- p %>%
    plotly::layout(
      title = list(
        text = plotTitle,
        x = 0.5,
        xanchor = "center"
      ),

      font = list(
        size = text_size
      ),

      annotations = c(
        axis_annotations,
        legend_annotations,
        source_annotation
      ),

      margin = list(
        l = 30,
        r = right_margin,
        t = 70,
        b = 140
      )
    )


  # ------------------------------------------------------------------
  # Strong hover contrast without rebuilding the Sankey.
  # ------------------------------------------------------------------

  # Group IDs carry the fill identity independently of tooltip strings.
  # Node -1 means a non-fill axis, which highlights adjacent links only.
  fill_values <- unique(links$fill_value)
  link_groups <- match(links$fill_value, fill_values) - 1L
  node_groups <- rep(-1L, nrow(nodes))
  fill_nodes <- which(nodes$variable == fill_var)
  node_groups[fill_nodes] <- match(nodes$label[fill_nodes], fill_values) - 1L

  p <- htmlwidgets::onRender(
    p,
    jsCode = r"---(
function(el, x, opts) {
  'use strict';

  // This hook owns only its own listeners; Plotly's tooltip handlers stay active.
  if (typeof el.__mixfishSankeyHoverCleanup === 'function') {
    el.__mixfishSankeyHoverCleanup();
  }

  opts = opts || {};

  function asArray(value) {
    if (value == null) return [];
    if (Array.isArray(value)) return value;
    if (ArrayBuffer.isView(value)) return Array.from(value);
    return [value];
  }

  function isIndex(value) {
    return typeof value === 'number' && Number.isInteger(value) && value >= 0;
  }

  function opacity(value, fallback) {
    return typeof value === 'number' && Number.isFinite(value)
      ? Math.max(0, Math.min(1, value))
      : fallback;
  }

  var traces = asArray(x && x.data);
  var traceIndex = traces.findIndex(function(trace) {
    return trace && trace.type === 'sankey';
  });
  if (traceIndex < 0 || typeof el.on !== 'function') return;

  var link = traces[traceIndex].link || {};
  var sources = asArray(link.source);
  var targets = asArray(link.target);
  if (!sources.length || sources.length !== targets.length) return;

  var linkGroups = asArray(opts.linkGroups);
  var nodeGroups = asArray(opts.nodeGroups);
  var baseOpacity = opacity(opts.baseOpacity, 0.50);
  var focusOpacity = opacity(opts.focusOpacity, 1);
  var dimOpacity = opacity(opts.dimOpacity, 0.08);

  // Original array indices are preserved by Plotly as pointNumber.
  // D3's own node/link index can differ when observations are removed.
  var nodeToLinks = new Map();
  var groupToLinks = new Map();

  function append(map, key, value) {
    if (!map.has(key)) map.set(key, []);
    map.get(key).push(value);
  }

  for (var i = 0; i < sources.length; i++) {
    if (isIndex(sources[i])) append(nodeToLinks, sources[i], i);
    if (isIndex(targets[i])) append(nodeToLinks, targets[i], i);
    if (isIndex(linkGroups[i])) append(groupToLinks, linkGroups[i], i);
  }

  var paths = [];
  var focus = null;
  var cleaned = false;

  function activeLinks() {
    if (!focus) return null;
    if (focus.kind === 'link') return new Set([focus.index]);

    var group = nodeGroups[focus.index];
    // A stock node selects that stock in every layer; other nodes select
    // only their incident links, avoiding unrelated merged downstream flows.
    return new Set(isIndex(group)
      ? (groupToLinks.get(group) || [])
      : (nodeToLinks.get(focus.index) || []));
  }

  function applyStyles() {
    var active = activeLinks();
    paths.forEach(function(item) {
      var alpha = active === null
        ? baseOpacity
        : (active.has(item.index) ? focusOpacity : dimOpacity);
      // Plotly uses a separate coloured stroke even for ordinary ribbons.
      item.element.style.setProperty('fill-opacity', String(alpha));
      item.element.style.setProperty('stroke-opacity', String(alpha));
    });
  }

  function refreshPaths() {
    if (cleaned) return;
    paths = [];
    el.querySelectorAll('path.sankey-link').forEach(function(path) {
      var datum = path.__data__;
      var point = datum && datum.link;
      if (!point || !isIndex(point.pointNumber)) return;
      if (point.pointNumber >= sources.length) return;
      if (point.curveNumber != null && point.curveNumber !== traceIndex) return;
      paths.push({element: path, index: point.pointNumber});
    });
    applyStyles();
  }

  function onHover(event) {
    if (cleaned || !event || !event.points || !event.points.length) return;
    var point = event.points[0];
    if (!point || !isIndex(point.pointNumber)) return;
    if (point.curveNumber != null && point.curveNumber !== traceIndex) return;

    var isLink = point.source !== undefined && point.target !== undefined;
    if (isLink && point.pointNumber >= sources.length) return;
    if (!isLink && !nodeToLinks.has(point.pointNumber)) return;

    focus = {kind: isLink ? 'link' : 'node', index: point.pointNumber};
    // Native Sankey hover applies its styling before emitting this event.
    applyStyles();
  }

  function reset() {
    if (cleaned) return;
    focus = null;
    applyStyles();
  }

  function onUnhover(event) {
    var point = event && event.points && event.points[0];
    if (point && point.curveNumber != null && point.curveNumber !== traceIndex) {
      return;
    }
    reset();
  }

  function removeListener(name, handler) {
    if (typeof el.removeListener === 'function') {
      el.removeListener(name, handler);
    } else if (typeof el.off === 'function') {
      el.off(name, handler);
    }
  }

  function cleanup() {
    if (cleaned) return;
    reset();
    cleaned = true;
    removeListener('plotly_hover', onHover);
    removeListener('plotly_unhover', onUnhover);
    removeListener('plotly_afterplot', refreshPaths);
    el.removeEventListener('mouseleave', reset);
    if (el.__mixfishSankeyHoverCleanup === cleanup) {
      delete el.__mixfishSankeyHoverCleanup;
    }
    paths = [];
  }

  el.on('plotly_hover', onHover);
  el.on('plotly_unhover', onUnhover);
  el.on('plotly_afterplot', refreshPaths);
  el.addEventListener('mouseleave', reset);
  el.__mixfishSankeyHoverCleanup = cleanup;

  // Initial afterplot can precede onRender; style the existing paths now.
  refreshPaths();
}
)---",
    data = list(
      linkGroups = unname(as.list(as.integer(link_groups))),
      nodeGroups = unname(as.list(as.integer(node_groups))),
      baseOpacity = link_base_opacity,
      focusOpacity = link_focus_opacity,
      dimOpacity = link_dim_opacity
    )
  )

  return(p)
}
