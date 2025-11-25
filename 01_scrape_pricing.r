# ==============================================================================
# SCOTCH WHISKY PRICING DATA ACQUISITION MODULE
# Production-grade web scraping with error handling and logging
# ==============================================================================

# Required packages
suppressPackageStartupMessages({
  library(tidyverse)
  library(rvest)
  library(httr)
  library(polite)
  library(lubridate)
  library(jsonlite)
  library(glue)
})

# ==============================================================================
# CONFIGURATION
# ==============================================================================

CONFIG <- list(
  output_dir = "data/raw/pricing",
  rate_limit_min = 2,
  rate_limit_max = 4,
  user_agent = "R Academic Research (github.com/yourusername/scotch-tariff-analysis)",
  log_file = "logs/scraping.log"
)

# Initialize logging
initialize_logging <- function() {
  dir.create(dirname(CONFIG$log_file), recursive = TRUE, showWarnings = FALSE)
  dir.create(CONFIG$output_dir, recursive = TRUE, showWarnings = FALSE)
  
  log_message(glue("=== Scraping session started: {now()} ==="))
}

log_message <- function(msg, level = "INFO") {
  timestamp <- format(now(), "%Y-%m-%d %H:%M:%S")
  log_entry <- glue("[{timestamp}] [{level}] {msg}")
  cat(log_entry, "\n", file = CONFIG$log_file, append = TRUE)
  message(log_entry)
}

# ==============================================================================
# DATA MODEL
# ==============================================================================

#' Define target bottles for analysis
#' 
#' Strategic selection rationale:
#' 
#' TIER 1 (Brown-Forman Highland Portfolio):
#'   - GlenDronach 12, 18, 21: Full range from entry → premium → ultra-premium
#'   - Primary analysis subjects for tariff impact assessment
#' 
#' TIER 2 (Highland Competitors - Direct Comparables):
#'   - Same region (Highland) = controls for terroir and production style
#'   - Age-matched where possible = controls for maturation costs
#'   - Multiple parent companies = tests company-specific tariff strategies
#'   - Rationale: Apples-to-apples pricing comparisons
#' 
#' TIER 3 (Category Benchmarks - Strategic Context):
#'   - Macallan 12: Premium category leader (pricing power indicator)
#'   - Glenlivet 12: Volume leader in mass premium segment
#'   - JW Black: Blended benchmark (tests single malt vs blend elasticity)
#' 
#' EXCLUDED:
#'   - Islay malts (Laphroaig, Lagavulin): Different flavor profile/consumer base
#'   - NAS (No Age Statement): Confounds pricing analysis
#'   - Limited distribution bottles: May not appear on retail sites
#' 
#' @return tibble with bottle metadata and search parameters
get_target_bottles <- function() {
  tribble(
    ~brand, ~product, ~age, ~type, ~region, ~company, ~tier, ~price_tier_gbp, ~url_slug,
    
    # ========================================================================
    # TIER 1: BROWN-FORMAN HIGHLAND PORTFOLIO (PRIMARY ANALYSIS)
    # ========================================================================
    "GlenDronach", "Original", "12", "Single Malt", "Highland", "Brown-Forman", 
    "Brown-Forman", "50-60",
    "glen+dronach+original+twelve+old+single+malt+scotch+whisky+highlands+scotland",
    
    "GlenDronach", "Allardice", "18", "Single Malt", "Highland", "Brown-Forman",
    "Brown-Forman", "90-110",
    "glen+dronach+allardice+eighteen+old+single+malt+scotch+whisky+highlands+scotland",
    
    "GlenDronach", "Parliament", "21", "Single Malt", "Highland", "Brown-Forman",
    "Brown-Forman", "160-180",
    "glen+dronach+parliament+21+old+single+malt+scotch+whisky+highlands+scotland",
    
    # ========================================================================
    # TIER 2: HIGHLAND COMPETITORS (DIRECT COMPARABLES)
    # ========================================================================
    # Age-matched Highland single malts for pricing benchmarks
    
    "Glenmorangie", "Original", "10", "Single Malt", "Highland", "Moët Hennessy",
    "Highland Competitor", "35-45",
    "glenmorangie+original+ten+old+single+malt+scotch+whisky+highlands+scotland",
    
    "Glenmorangie", "18 Year", "18", "Single Malt", "Highland", "Moët Hennessy",
    "Highland Competitor", "90-110",
    "glenmorangie+eighteen+old+single+malt+scotch+whisky+highlands+scotland",
    
    "Dalmore", "12 Year", "12", "Single Malt", "Highland", "Whyte & Mackay",
    "Highland Competitor", "50-65",
    "dalmore+twelve+old+single+malt+scotch+whisky+highlands+scotland",
    
    "Dalmore", "18 Year", "18", "Single Malt", "Highland", "Whyte & Mackay",
    "Highland Competitor", "140-160",
    "dalmore+eighteen+old+single+malt+scotch+whisky+highlands+scotland",
    
    "Oban", "14 Year", "14", "Single Malt", "Highland", "Diageo",
    "Highland Competitor", "60-75",
    "oban+fourteen+old+single+malt+scotch+whisky+highlands+scotland",
    
    # ========================================================================
    # TIER 3: CATEGORY BENCHMARKS (STRATEGIC CONTEXT)
    # ========================================================================
    # Non-Highland comparisons for category-level insights
    
    "Macallan", "Double Cask", "12", "Single Malt", "Speyside", "Edrington",
    "Premium Benchmark", "65-75",
    "macallan+double+cask+twelve+old+single+malt+scotch+whisky+scotland",
    
    "Glenlivet", "Founder's Reserve", "NAS", "Single Malt", "Speyside", "Pernod Ricard",
    "Volume Leader", "30-40",
    "glenlivet+founder+reserve+single+malt+scotch+whisky+speyside+scotland",
    
    "Johnnie Walker", "Black Label", "12", "Blended", "Blended", "Diageo",
    "Blended Benchmark", "30-40",
    "johnnie+walker+black+label+twelve+old+scotch+whisky+scotland"
  )
}

# ==============================================================================
# SCRAPING STRATEGIES (Strategy Pattern)
# ==============================================================================

#' Base scraper class structure
#' Each scraper implements: scrape(), parse(), validate()

scrape_wine_searcher <- function(url_slug, region = "usa") {
  url <- build_wine_searcher_url(url_slug, region)
  
  tryCatch({
    log_message(glue("Scraping Wine-Searcher: {region}/{url_slug}"))
    
    # Polite scraping with rate limiting
    session <- bow(url, user_agent = CONFIG$user_agent)
    apply_rate_limit()
    page <- scrape(session)
    
    # Parse results
    price_data <- parse_wine_searcher_response(page)
    
    # Validate and return
    validate_price_data(price_data, url)
    
    price_data %>%
      mutate(
        source = "wine-searcher",
        region = region,
        url = url,
        scraped_at = now()
      )
    
  }, error = function(e) {
    log_message(glue("Error scraping {url}: {e$message}"), level = "ERROR")
    create_error_record(url, region, e$message)
  })
}

scrape_totalwine <- function(search_term) {
  url <- build_totalwine_url(search_term)
  
  tryCatch({
    log_message(glue("Scraping Total Wine: {search_term}"))
    
    apply_rate_limit()
    page <- read_html(url)
    
    price_data <- parse_totalwine_response(page)
    validate_price_data(price_data, url)
    
    price_data %>%
      mutate(
        source = "totalwine",
        region = "usa",
        url = url,
        scraped_at = now()
      )
    
  }, error = function(e) {
    log_message(glue("Error scraping Total Wine: {e$message}"), level = "ERROR")
    NULL
  })
}

# ==============================================================================
# URL BUILDERS
# ==============================================================================

build_wine_searcher_url <- function(url_slug, region) {
  glue("https://www.wine-searcher.com/find/{url_slug}/1/{region}")
}

build_totalwine_url <- function(search_term) {
  glue("https://www.totalwine.com/search/all?text={URLencode(search_term)}")
}

# ==============================================================================
# PARSING FUNCTIONS (Single Responsibility)
# ==============================================================================

parse_wine_searcher_response <- function(page) {
  # Extract average price
  avg_price_text <- page %>%
    html_nodes(".highlight, .price") %>%
    html_text() %>%
    str_extract("\\$[0-9,]+") %>%
    na.omit() %>%
    first()
  
  avg_price <- parse_currency(avg_price_text)
  
  # Extract offer count
  n_offers <- page %>%
    html_nodes("text") %>%
    html_text() %>%
    str_extract("\\d+ offers") %>%
    na.omit() %>%
    first() %>%
    parse_number()
  
  tibble(
    avg_price_usd = avg_price,
    n_offers = n_offers %||% NA_integer_
  )
}

parse_totalwine_response <- function(page) {
  price_text <- page %>%
    html_nodes(".price, .productPrice") %>%
    html_text() %>%
    first()
  
  product_name <- page %>%
    html_nodes(".product-name, h3") %>%
    html_text() %>%
    first() %>%
    str_trim()
  
  tibble(
    avg_price_usd = parse_currency(price_text),
    product_name = product_name %||% NA_character_,
    n_offers = 1L
  )
}

# ==============================================================================
# UTILITY FUNCTIONS
# ==============================================================================

parse_currency <- function(text) {
  if (is.null(text) || is.na(text)) return(NA_real_)
  text %>%
    str_extract("\\$?[0-9,.]+") %>%
    str_remove_all("[$,]") %>%
    as.numeric()
}

apply_rate_limit <- function() {
  delay <- runif(1, CONFIG$rate_limit_min, CONFIG$rate_limit_max)
  log_message(glue("Rate limiting: {round(delay, 1)}s delay"), level = "DEBUG")
  Sys.sleep(delay)
}

validate_price_data <- function(data, url) {
  if (is.null(data) || nrow(data) == 0) {
    stop(glue("No data returned from {url}"))
  }
  
  if (is.na(data$avg_price_usd) || data$avg_price_usd <= 0) {
    log_message(glue("Warning: Invalid price data from {url}"), level = "WARN")
  }
  
  invisible(data)
}

create_error_record <- function(url, region, error_msg) {
  tibble(
    avg_price_usd = NA_real_,
    n_offers = NA_integer_,
    source = "error",
    region = region,
    url = url,
    scraped_at = now(),
    error_message = error_msg
  )
}

# ==============================================================================
# ORCHESTRATION
# ==============================================================================

#' Main scraping orchestrator
#' 
#' @param bottles tibble of target bottles
#' @param regions character vector of regions to scrape
#' @param use_backup logical, whether to try backup scrapers
#' @return tibble with all scraped results
scrape_all_bottles <- function(bottles = get_target_bottles(),
                                regions = c("usa", "uk"),
                                use_backup = TRUE) {
  
  log_message(glue("Starting scrape for {nrow(bottles)} bottles across {length(regions)} regions"))
  
  results <- list()
  
  for (i in seq_len(nrow(bottles))) {
    bottle <- bottles[i, ]
    log_message(glue("Processing: {bottle$brand} {bottle$product} {bottle$age}"))
    
    # Primary scraping: Wine-Searcher
    for (region in regions) {
      result <- scrape_wine_searcher(bottle$url_slug, region) %>%
        enrich_with_bottle_metadata(bottle)
      
      results[[length(results) + 1]] <- result
    }
    
    # Backup scraping: Total Wine (USA only)
    if (use_backup && "usa" %in% regions) {
      search_term <- glue("{bottle$brand} {bottle$product} {bottle$age}")
      backup_result <- scrape_totalwine(search_term)
      
      if (!is.null(backup_result)) {
        backup_result <- enrich_with_bottle_metadata(backup_result, bottle)
        results[[length(results) + 1]] <- backup_result
      }
    }
  }
  
  log_message(glue("Scraping complete: {length(results)} records collected"))
  bind_rows(results)
}

#' Enrich scraped data with bottle metadata
enrich_with_bottle_metadata <- function(data, bottle) {
  data %>%
    mutate(
      brand = bottle$brand,
      product = bottle$product,
      age = bottle$age,
      type = bottle$type,
      region = bottle$region,
      company = bottle$company,
      tier = bottle$tier,
      price_tier_gbp = bottle$price_tier_gbp
    )
}

#' Validate bottle selection strategy
#' 
#' Ensures competitive set is well-designed for analysis
validate_bottle_selection <- function(bottles) {
  issues <- list()
  
  # Check 1: Do we have Brown-Forman bottles?
  bf_count <- sum(bottles$company == "Brown-Forman")
  if (bf_count == 0) {
    issues$no_bf_bottles <- "No Brown-Forman bottles in selection"
  } else {
    message(sprintf("✓ %d Brown-Forman bottles selected", bf_count))
  }
  
  # Check 2: Do we have age-matched Highland competitors?
  bf_ages <- bottles %>% 
    filter(company == "Brown-Forman") %>% 
    pull(age) %>% 
    unique()
  
  highland_comp_ages <- bottles %>% 
    filter(tier == "Highland Competitor") %>% 
    pull(age) %>% 
    unique()
  
  missing_matches <- setdiff(bf_ages, highland_comp_ages)
  if (length(missing_matches) > 0) {
    issues$missing_age_matches <- sprintf(
      "Brown-Forman age statements without Highland competitors: %s",
      paste(missing_matches, collapse = ", ")
    )
  } else {
    message(sprintf("✓ All %d Brown-Forman age statements have Highland competitors", 
                   length(bf_ages)))
  }
  
  # Check 3: Regional diversity for analysis
  regions <- bottles %>% count(region) %>% arrange(desc(n))
  if (nrow(regions) < 2) {
    issues$low_regional_diversity <- "Only one region represented - limits comparative analysis"
  } else {
    message(sprintf("✓ %d regions represented: %s", 
                   nrow(regions), 
                   paste(regions$region, collapse = ", ")))
  }
  
  # Check 4: Do we have both single malt and blended?
  types <- unique(bottles$type)
  if (!"Blended" %in% types) {
    issues$no_blended <- "No blended scotch for category elasticity comparison"
  } else {
    message("✓ Both single malt and blended scotch included")
  }
  
  # Report issues
  if (length(issues) > 0) {
    warning("Bottle selection validation issues:")
    iwalk(issues, ~message(sprintf("  ⚠ %s: %s", .y, .x)))
  } else {
    message("✓ Bottle selection validation passed - well-designed competitive set")
  }
  
  invisible(issues)
}

# ==============================================================================
# HISTORICAL SIMULATION (Fallback Strategy)
# ==============================================================================

#' Generate historical price estimates from current price
#' 
#' @param current_price numeric, current scraped price
#' @param start_date date, start of historical period
#' @param end_date date, end of historical period
#' @param tariff_periods tibble with tariff timeline
#' @return tibble with monthly historical prices
simulate_historical_prices <- function(current_price,
                                       start_date = as.Date("2019-01-01"),
                                       end_date = today(),
                                       tariff_periods) {
  
  if (is.na(current_price) || current_price <= 0) {
    log_message("Cannot simulate historical prices: invalid current price", level = "WARN")
    return(tibble())
  }
  
  dates <- seq.Date(from = start_date, to = end_date, by = "month")
  
  # Model: Price = Base_trend × Tariff_effect × Noise
  base_prices <- calculate_base_trend(current_price, dates, end_date)
  tariff_effects <- calculate_tariff_effects(dates, tariff_periods)
  noise <- rnorm(length(dates), mean = 1, sd = 0.03)
  
  tibble(
    date = dates,
    price_usd = base_prices * tariff_effects * noise,
    source = "simulated"
  )
}

calculate_base_trend <- function(current_price, dates, end_date) {
  # Simple inflation model: 2% annual
  years_from_end <- as.numeric(dates - end_date) / 365
  current_price * (1 + 0.02)^years_from_end
}

calculate_tariff_effects <- function(dates, tariff_periods) {
  effects <- rep(1.0, length(dates))
  
  for (i in seq_along(dates)) {
    # Check if date falls in any tariff period
    active_tariff <- tariff_periods %>%
      filter(start_date <= dates[i], end_date >= dates[i]) %>%
      slice(1)
    
    if (nrow(active_tariff) > 0) {
      # Apply tariff with 50-70% pass-through rate
      pass_through <- runif(1, 0.5, 0.7)
      effects[i] <- 1 + (active_tariff$tariff_rate * pass_through)
    }
  }
  
  effects
}

#' Generate historical data for all bottles with valid current prices
generate_historical_dataset <- function(current_prices, tariff_periods) {
  log_message("Generating historical price estimates")
  
  current_prices %>%
    filter(!is.na(avg_price_usd), avg_price_usd > 0, region == "usa") %>%
    distinct(brand, product, age, .keep_all = TRUE) %>%
    rowwise() %>%
    do({
      bottle <- .
      historical <- simulate_historical_prices(
        current_price = bottle$avg_price_usd,
        tariff_periods = tariff_periods
      )
      
      if (nrow(historical) > 0) {
        historical %>%
          mutate(
            brand = bottle$brand,
            product = bottle$product,
            age = bottle$age,
            type = bottle$type,
            company = bottle$company
          )
      } else {
        tibble()
      }
    }) %>%
    ungroup()
}

# ==============================================================================
# PERSISTENCE
# ==============================================================================

#' Save scraped data with timestamp
save_pricing_data <- function(data, prefix = "scraped_prices") {
  timestamp <- format(today(), "%Y%m%d")
  
  # CSV for interoperability
  csv_path <- glue("{CONFIG$output_dir}/{prefix}_{timestamp}.csv")
  write_csv(data, csv_path)
  log_message(glue("Saved CSV: {csv_path}"))
  
  # RDS for R-specific features
  rds_path <- str_replace(csv_path, "\\.csv$", ".rds")
  saveRDS(data, rds_path)
  log_message(glue("Saved RDS: {rds_path}"))
  
  invisible(data)
}

#' Load most recent scraped data
load_latest_pricing_data <- function(prefix = "scraped_prices") {
  pattern <- glue("{prefix}_.*\\.csv")
  files <- list.files(CONFIG$output_dir, pattern = pattern, full.names = TRUE)
  
  if (length(files) == 0) {
    stop(glue("No pricing data files found matching pattern: {pattern}"))
  }
  
  latest_file <- files[which.max(file.info(files)$mtime)]
  log_message(glue("Loading: {latest_file}"))
  
  read_csv(latest_file, show_col_types = FALSE)
}

# ==============================================================================
# MAIN EXECUTION
# ==============================================================================

#' Main entry point for scraping pipeline
#' 
#' @export
main <- function() {
  initialize_logging()
  
  # Load and validate bottle selection
  bottles <- get_target_bottles()
  validate_bottle_selection(bottles)
  
  # Load tariff timeline for simulation
  tariff_periods <- tibble(
    period = c("Pre-Tariff", "25% Tariff", "Suspension", "10% Tariff", "Current"),
    start_date = as.Date(c("2017-01-01", "2019-10-18", "2021-03-01", 
                           "2025-04-05", "2025-05-28")),
    end_date = as.Date(c("2019-10-17", "2021-02-28", "2025-04-04", 
                        "2025-05-27", "2026-06-30")),
    tariff_rate = c(0.00, 0.25, 0.00, 0.10, 0.00)
  )
  
  # Execute scraping
  current_prices <- scrape_all_bottles(bottles, regions = c("usa", "uk"))
  
  # Save current prices
  save_pricing_data(current_prices, prefix = "scraped_prices")
  
  # Generate historical estimates
  historical_prices <- generate_historical_dataset(current_prices, tariff_periods)
  save_pricing_data(historical_prices, prefix = "simulated_historical")
  
  # Summary report
  print_scraping_summary(current_prices)
  
  # Print competitive set summary
  print_competitive_analysis_summary(current_prices)
  
  log_message("=== Scraping pipeline complete ===")
  
  invisible(list(
    current = current_prices,
    historical = historical_prices
  ))
}

#' Print summary of scraping results
print_scraping_summary <- function(data) {
  cat("\n")
  cat("================================================================================\n")
  cat("SCRAPING SUMMARY\n")
  cat("================================================================================\n\n")
  
  summary <- data %>%
    group_by(brand, region, source) %>%
    summarise(
      n_records = n(),
      avg_price = mean(avg_price_usd, na.rm = TRUE),
      success_rate = mean(!is.na(avg_price_usd)),
      .groups = "drop"
    )
  
  print(summary, n = Inf)
  
  cat("\n")
  cat(glue("Total records: {nrow(data)}"), "\n")
  cat(glue("Successful scrapes: {sum(!is.na(data$avg_price_usd))}"), "\n")
  cat(glue("Success rate: {scales::percent(mean(!is.na(data$avg_price_usd)))}"), "\n")
  cat("\n")
}

#' Print competitive set analysis summary
print_competitive_analysis_summary <- function(data) {
  cat("\n")
  cat("================================================================================\n")
  cat("COMPETITIVE SET ANALYSIS\n")
  cat("================================================================================\n\n")
  
  # Filter to successful USA scrapes only
  usa_data <- data %>%
    filter(region == "usa", !is.na(avg_price_usd))
  
  if (nrow(usa_data) == 0) {
    cat("⚠ No successful USA price data for competitive analysis\n\n")
    return(invisible(NULL))
  }
  
  # Brown-Forman vs Highland Competitors
  cat("BROWN-FORMAN vs HIGHLAND COMPETITORS (Age-Matched):\n\n")
  
  competitive_comparison <- usa_data %>%
    filter(tier %in% c("Brown-Forman", "Highland Competitor")) %>%
    group_by(tier, age) %>%
    summarise(
      n_bottles = n(),
      avg_price = mean(avg_price_usd, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    arrange(age, tier)
  
  if (nrow(competitive_comparison) > 0) {
    print(competitive_comparison)
    
    # Calculate Brown-Forman premium/discount
    cat("\nBrown-Forman Price Positioning:\n")
    
    bf_premium <- competitive_comparison %>%
      select(tier, age, avg_price) %>%
      pivot_wider(names_from = tier, values_from = avg_price) %>%
      mutate(
        bf_premium_pct = (`Brown-Forman` - `Highland Competitor`) / `Highland Competitor` * 100
      ) %>%
      filter(!is.na(bf_premium_pct))
    
    if (nrow(bf_premium) > 0) {
      for (i in seq_len(nrow(bf_premium))) {
        row <- bf_premium[i,]
        direction <- if(row$bf_premium_pct > 0) "premium" else "discount"
        cat(sprintf("  • %s year: %.1f%% %s vs Highland competitors\n", 
                   row$age, abs(row$bf_premium_pct), direction))
      }
    }
  } else {
    cat("  No age-matched competitive data available\n")
  }
  
  # Category comparison
  cat("\n\nCATEGORY COMPARISON (Single Malt vs Blended):\n\n")
  
  category_summary <- usa_data %>%
    group_by(type) %>%
    summarise(
      n_bottles = n(),
      avg_price = mean(avg_price_usd, na.rm = TRUE),
      price_range = sprintf("$%.0f - $%.0f", 
                           min(avg_price_usd, na.rm = TRUE),
                           max(avg_price_usd, na.rm = TRUE)),
      .groups = "drop"
    )
  
  print(category_summary)
  
  # Regional comparison
  cat("\n\nREGIONAL DIVERSITY:\n\n")
  
  regional_summary <- usa_data %>%
    group_by(region = coalesce(region, "Unknown")) %>%
    summarise(
      n_bottles = n(),
      avg_price = mean(avg_price_usd, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    arrange(desc(n_bottles))
  
  print(regional_summary)
  
  cat("\n")
  cat("================================================================================\n\n")
  
  invisible(NULL)
}

# Execute if run directly
if (!interactive()) {
  main()
}
