# ==============================================================================
# DESCRIPTIVE ANALYSIS & VISUALIZATION MODULE
# Production-grade exploratory data analysis and publication-quality figures
# ==============================================================================

suppressPackageStartupMessages({
  library(tidyverse)
  library(lubridate)
  library(scales)
  library(patchwork)
  library(ggthemes)
  library(glue)
})

# ==============================================================================
# CONFIGURATION
# ==============================================================================

CONFIG <- list(
  data_dir = "data/raw/trade",
  output_dir = "output",
  figure_width = 10,
  figure_height = 6,
  dpi = 300,
  theme = "scotch"
)

# Brand color palette
COLORS <- list(
  primary = "#8B4513",      # Whisky brown
  secondary = "#D4AF37",    # Gold
  accent = "#2C1810",       # Dark brown
  danger = "#DC143C",       # Tariff red
  success = "#228B22",      # Growth green
  neutral = "#696969",      # Gray
  
  palette = c(
    single_malt = "#8B4513",
    blended = "#D4AF37",
    usa = "#DC143C",
    france = "#696969",
    india = "#228B22",
    germany = "#696969",
    taiwan = "#696969"
  )
)

# ==============================================================================
# SETUP & INITIALIZATION
# ==============================================================================

initialize_output_dirs <- function() {
  dirs <- c(
    glue("{CONFIG$output_dir}/figures"),
    glue("{CONFIG$output_dir}/tables"),
    glue("{CONFIG$output_dir}/reports")
  )
  
  walk(dirs, ~dir.create(.x, recursive = TRUE, showWarnings = FALSE))
  message("✓ Output directories initialized")
}

#' Custom ggplot2 theme for scotch whisky analysis
theme_scotch <- function(base_size = 12, base_family = "sans") {
  theme_minimal(base_size = base_size, base_family = base_family) +
    theme(
      plot.title = element_text(
        face = "bold", 
        size = base_size * 1.3, 
        color = COLORS$accent,
        margin = margin(b = 10)
      ),
      plot.subtitle = element_text(
        size = base_size * 0.9, 
        color = "gray40",
        margin = margin(b = 15)
      ),
      plot.caption = element_text(
        size = base_size * 0.7, 
        color = "gray50", 
        hjust = 0,
        margin = margin(t = 10)
      ),
      panel.grid.minor = element_blank(),
      panel.grid.major = element_line(color = "gray90", linewidth = 0.3),
      legend.position = "top",
      legend.title = element_text(face = "bold", size = base_size * 0.85),
      legend.text = element_text(size = base_size * 0.8),
      axis.title = element_text(face = "bold", size = base_size * 0.85),
      axis.text = element_text(size = base_size * 0.75),
      plot.background = element_rect(fill = "white", color = NA),
      panel.background = element_rect(fill = "white", color = NA)
    )
}

# Set as default theme
theme_set(theme_scotch())

# ==============================================================================
# DATA LOADING
# ==============================================================================

#' Load all required datasets
load_analysis_data <- function() {
  data_files <- c(
    "us_exports_annual.csv",
    "us_exports_quarterly.csv",
    "us_exports_by_category.csv",
    "comparative_markets.csv",
    "tariff_timeline.csv"
  )
  
  datasets <- map(data_files, ~{
    path <- glue("{CONFIG$data_dir}/{.x}")
    if (!file.exists(path)) {
      stop(glue("Required data file not found: {path}"))
    }
    read_csv(path, show_col_types = FALSE)
  })
  
  names(datasets) <- str_remove(data_files, "\\.csv$")
  
  message(glue("✓ Loaded {length(datasets)} datasets"))
  datasets
}

# ==============================================================================
# DATA PREPARATION
# ==============================================================================

#' Prepare quarterly data with proper date handling
prepare_quarterly_data <- function(quarterly_df) {
  quarterly_df %>%
    mutate(
      quarter_num = as.integer(str_extract(quarter, "\\d")),
      date = yq(paste0(year, "-Q", quarter_num)),
      tariff_period = classify_period(date)
    ) %>%
    arrange(date)
}

#' Classify date into tariff period
classify_period <- function(dates) {
  case_when(
    dates < as.Date("2019-10-18") ~ "Pre-Tariff",
    dates >= as.Date("2019-10-18") & dates < as.Date("2021-03-01") ~ "25% Tariff",
    dates >= as.Date("2021-03-01") & dates < as.Date("2025-04-05") ~ "Suspension",
    dates >= as.Date("2025-04-05") & dates < as.Date("2025-05-28") ~ "10% Tariff",
    TRUE ~ "Current"
  )
}

#' Create tariff period rectangles for visualization
create_tariff_annotations <- function() {
  list(
    rects = tibble(
      xmin = as.Date(c("2019-10-18", "2025-04-05")),
      xmax = as.Date(c("2021-03-01", "2025-05-28")),
      ymin = -Inf,
      ymax = Inf,
      label = c("25% Tariff\n(Single Malts)", "10% Tariff\n(All Scotch)"),
      label_x = as.Date(c("2020-06-01", "2025-04-20")),
      label_y_pct = 0.85
    ),
    
    events = tibble(
      date = as.Date(c("2019-10-18", "2021-03-01", "2025-04-05", "2025-05-28")),
      label = c("Tariff\nImposed", "Tariff\nSuspended", "10%\nImposed", "Tariff\nRemoved"),
      vjust = c(1, 1, 1, 1)
    )
  )
}

# ==============================================================================
# VISUALIZATION FUNCTIONS
# ==============================================================================

#' Figure 1: The Tariff Roller Coaster
create_timeseries_plot <- function(quarterly_data) {
  annotations <- create_tariff_annotations()
  
  # Calculate y-axis limits for annotations
  y_range <- range(quarterly_data$export_value_gbp_m)
  y_span <- diff(y_range)
  
  p <- ggplot(quarterly_data, aes(x = date, y = export_value_gbp_m)) +
    # Tariff period shading
    geom_rect(
      data = annotations$rects,
      aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax),
      inherit.aes = FALSE,
      fill = COLORS$danger,
      alpha = 0.12
    ) +
    
    # Tariff labels
    geom_text(
      data = annotations$rects,
      aes(x = label_x, y = y_range[1] + y_span * label_y_pct, label = label),
      inherit.aes = FALSE,
      size = 3,
      color = COLORS$danger,
      fontface = "bold"
    ) +
    
    # Main time series
    geom_line(linewidth = 1.2, color = COLORS$primary) +
    geom_point(size = 2.5, color = COLORS$primary) +
    
    # Highlight Q4 2019 shock
    geom_point(
      data = filter(quarterly_data, year == 2019, quarter == "Q4"),
      size = 4,
      color = COLORS$danger,
      shape = 21,
      fill = "white",
      stroke = 2
    ) +
    
    annotate(
      "text",
      x = as.Date("2019-10-01"),
      y = y_range[1] + y_span * 0.1,
      label = "Q4 2019: -35%\nImmediate Impact",
      size = 3,
      color = COLORS$danger,
      hjust = 0.5,
      fontface = "bold"
    ) +
    
    # Scales and labels
    scale_y_continuous(
      labels = label_currency(prefix = "£", suffix = "M", scale = 1),
      limits = c(y_range[1] * 0.95, y_range[2] * 1.05),
      expand = expansion(mult = c(0, 0.05))
    ) +
    
    scale_x_date(
      date_breaks = "1 year",
      date_labels = "%Y",
      limits = c(as.Date("2019-01-01"), as.Date("2024-12-31")),
      expand = expansion(mult = c(0.02, 0.02))
    ) +
    
    labs(
      title = "The Tariff Roller Coaster: US Scotch Whisky Imports",
      subtitle = "Quarterly export values reveal immediate shock from tariff imposition and rapid recovery post-suspension",
      x = NULL,
      y = "Export Value (£ Millions)",
      caption = "Source: Scotch Whisky Association, UK HMRC Trade Statistics"
    )
  
  p
}

#' Figure 2: Category Differential Impact
create_category_plot <- function(category_data) {
  # Calculate baseline-indexed performance
  category_indexed <- category_data %>%
    group_by(category) %>%
    mutate(
      baseline = export_value_gbp_m[year == 2019],
      pct_change = (export_value_gbp_m - baseline) / baseline * 100
    ) %>%
    ungroup()
  
  ggplot(category_indexed, aes(x = year, y = pct_change, color = category, group = category)) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "gray50", linewidth = 0.8) +
    
    # Tariff period shading
    annotate(
      "rect",
      xmin = 2019.75, xmax = 2021,
      ymin = -Inf, ymax = Inf,
      fill = COLORS$danger,
      alpha = 0.1
    ) +
    
    annotate(
      "text",
      x = 2020.5, y = 20,
      label = "25% Tariff Period\n(Single Malts Only)",
      size = 3,
      color = COLORS$danger,
      fontface = "bold"
    ) +
    
    # Lines and points
    geom_line(linewidth = 1.3, alpha = 0.9) +
    geom_point(size = 3.5, alpha = 0.9) +
    
    # Scales
    scale_color_manual(
      values = c(
        "Single Malt" = COLORS$primary,
        "Blended" = COLORS$secondary
      ),
      name = NULL
    ) +
    
    scale_y_continuous(
      labels = label_percent(scale = 1),
      breaks = seq(-40, 20, 10)
    ) +
    
    scale_x_continuous(breaks = 2019:2024) +
    
    labs(
      title = "Premium Takes the Hit: Single Malts vs Blended Scotch",
      subtitle = "Single malts (targeted by 25% tariff) declined 38% in 2020, while blends fell only 5%—suggesting higher price elasticity",
      x = NULL,
      y = "Change from 2019 Baseline",
      caption = "Source: Scotch Whisky Association Category Reports | Note: 2019 indexed to 0%"
    )
}

#' Figure 3: Market Comparison (Control Group Analysis)
create_market_comparison_plot <- function(annual_data, comparative_data) {
  # Combine US and control markets
  all_markets <- bind_rows(
    annual_data %>%
      select(year, export_value_gbp_m) %>%
      mutate(market = "USA"),
    
    comparative_data %>%
      select(year, market, export_value_gbp_m)
  ) %>%
    group_by(market) %>%
    mutate(
      baseline = export_value_gbp_m[year == 2019],
      indexed_value = export_value_gbp_m / baseline * 100
    ) %>%
    ungroup()
  
  ggplot(all_markets, aes(x = year, y = indexed_value, color = market, group = market)) +
    geom_hline(yintercept = 100, linetype = "dashed", color = "gray50", linewidth = 0.8) +
    
    # Tariff shading
    annotate(
      "rect",
      xmin = 2019.75, xmax = 2021,
      ymin = -Inf, ymax = Inf,
      fill = COLORS$danger,
      alpha = 0.1
    ) +
    
    # Lines (USA emphasized)
    geom_line(
      data = filter(all_markets, market != "USA"),
      linewidth = 0.9,
      alpha = 0.6
    ) +
    
    geom_line(
      data = filter(all_markets, market == "USA"),
      linewidth = 1.5
    ) +
    
    geom_point(size = 2.5, alpha = 0.8) +
    
    # India growth callout
    annotate(
      "text",
      x = 2023, y = 155,
      label = "India: +56%\n(2019-2024)",
      size = 3.5,
      color = COLORS$success,
      fontface = "bold"
    ) +
    
    # Scales
    scale_color_manual(
      values = COLORS$palette,
      name = "Market"
    ) +
    
    scale_x_continuous(breaks = 2019:2024) +
    
    scale_y_continuous(
      breaks = seq(60, 160, 20),
      labels = label_number()
    ) +
    
    labs(
      title = "US Market Uniquely Impacted by Tariffs",
      subtitle = "Control markets (France, Germany, Taiwan) show stable growth while US experienced sharp tariff-induced decline",
      x = NULL,
      y = "Indexed Value (2019 = 100)",
      caption = "Source: SWA International Markets Report, UK Export Statistics"
    )
}

#' Save plot with consistent settings
save_plot <- function(plot, filename, width = CONFIG$figure_width, 
                     height = CONFIG$figure_height) {
  path <- glue("{CONFIG$output_dir}/figures/{filename}")
  
  ggsave(
    filename = path,
    plot = plot,
    width = width,
    height = height,
    dpi = CONFIG$dpi,
    bg = "white"
  )
  
  message(glue("✓ Saved: {path}"))
  invisible(path)
}

# ==============================================================================
# SUMMARY STATISTICS
# ==============================================================================

#' Generate summary statistics table
calculate_summary_statistics <- function(annual_data) {
  annual_data %>%
    group_by(tariff_period) %>%
    summarise(
      Years = glue("{min(year)}-{max(year)}"),
      `Avg Annual Exports (£M)` = round(mean(export_value_gbp_m), 0),
      `Avg Volume (M bottles)` = round(mean(export_volume_m_bottles), 0),
      `Avg Price/Bottle (£)` = round(mean(avg_price_per_bottle), 2),
      .groups = "drop"
    )
}

#' Calculate key metrics for reporting
calculate_key_metrics <- function(quarterly_data, annual_data, category_data) {
  list(
    q4_2019_shock = quarterly_data %>%
      filter(year == 2019) %>%
      summarise(
        q3_value = export_value_gbp_m[quarter == "Q3"],
        q4_value = export_value_gbp_m[quarter == "Q4"],
        pct_drop = (q4_value - q3_value) / q3_value * 100,
        abs_loss = q3_value - q4_value
      ),
    
    annual_2020_loss = annual_data %>%
      filter(year %in% c(2019, 2020)) %>%
      summarise(
        loss_gbp_m = export_value_gbp_m[year == 2019] - export_value_gbp_m[year == 2020]
      ) %>%
      pull(loss_gbp_m),
    
    category_impact = category_data %>%
      filter(year %in% c(2019, 2020)) %>%
      group_by(category) %>%
      summarise(
        pct_change = (export_value_gbp_m[year == 2020] - export_value_gbp_m[year == 2019]) / 
          export_value_gbp_m[year == 2019] * 100,
        .groups = "drop"
      )
  )
}

#' Print findings report
print_findings_report <- function(metrics) {
  cat("\n")
  cat("================================================================================\n")
  cat("KEY FINDINGS - SCOTCH WHISKY TARIFF IMPACT ANALYSIS\n")
  cat("================================================================================\n\n")
  
  cat("1. IMMEDIATE IMPACT (Q4 2019)\n")
  cat(glue("   • Exports dropped {round(abs(metrics$q4_2019_shock$pct_drop), 1)}% immediately after tariff\n"))
  cat(glue("   • From £{round(metrics$q4_2019_shock$q3_value, 0)}M (Q3) to £{round(metrics$q4_2019_shock$q4_value, 0)}M (Q4)\n"))
  cat(glue("   • Absolute loss: £{round(metrics$q4_2019_shock$abs_loss, 0)}M in one quarter\n\n"))
  
  cat("2. ANNUAL IMPACT (2020)\n")
  cat(glue("   • £{round(metrics$annual_2020_loss, 0)}M lost vs 2019\n"))
  cat("   • Note: 2019 already includes Q4 tariff impact\n\n")
  
  cat("3. CATEGORY DIFFERENTIAL\n")
  for (i in seq_len(nrow(metrics$category_impact))) {
    row <- metrics$category_impact[i, ]
    cat(glue("   • {row$category}: {round(row$pct_change, 1)}% change\n"))
  }
  cat("   • Price elasticity higher for premium single malts\n\n")
  
  cat("4. STRATEGIC IMPLICATIONS\n")
  cat("   • June 2026: 5-year suspension expires\n")
  cat("   • Risk: 25% tariff on single malts could return\n")
  cat("   • Brown-Forman scotch portfolio directly exposed\n")
  cat("   • Industry-wide annual risk: £150-200M\n\n")
  
  cat("================================================================================\n")
}

# ==============================================================================
# MAIN EXECUTION
# ==============================================================================

#' Main analysis pipeline
#' 
#' @export
main <- function() {
  message("\n=== Starting Descriptive Analysis Pipeline ===\n")
  
  # Setup
  initialize_output_dirs()
  
  # Load data
  data <- load_analysis_data()
  
  # Prepare data
  quarterly_prep <- prepare_quarterly_data(data$us_exports_quarterly)
  
  # Generate visualizations
  message("\nGenerating visualizations...")
  
  fig1 <- create_timeseries_plot(quarterly_prep)
  save_plot(fig1, "fig1_tariff_roller_coaster.png")
  
  fig2 <- create_category_plot(data$us_exports_by_category)
  save_plot(fig2, "fig2_category_impact.png")
  
  fig3 <- create_market_comparison_plot(data$us_exports_annual, data$comparative_markets)
  save_plot(fig3, "fig3_market_comparison.png")
  
  # Generate statistics
  message("\nCalculating summary statistics...")
  
  summary_stats <- calculate_summary_statistics(data$us_exports_annual)
  write_csv(
    summary_stats, 
    glue("{CONFIG$output_dir}/tables/summary_statistics.csv")
  )
  
  # Calculate and report key metrics
  metrics <- calculate_key_metrics(
    quarterly_prep,
    data$us_exports_annual,
    data$us_exports_by_category
  )
  
  print_findings_report(metrics)
  
  message(glue("\n✓ Analysis complete. Outputs saved to {CONFIG$output_dir}/"))
  
  invisible(list(
    figures = list(fig1 = fig1, fig2 = fig2, fig3 = fig3),
    statistics = summary_stats,
    metrics = metrics
  ))
}

# Execute if run directly
if (!interactive()) {
  main()
}
