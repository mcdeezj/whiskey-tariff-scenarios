# ==============================================================================
# ENVIRONMENT SETUP
# Scotch Whisky Tariff Analysis Project
# ==============================================================================

cat("
================================================================================
SCOTCH WHISKY TARIFF ANALYSIS - ENVIRONMENT SETUP
================================================================================
\n")

# ==============================================================================
# REQUIRED PACKAGES
# ==============================================================================

required_packages <- c(
  # Core tidyverse
  "tidyverse",      # Data wrangling and visualization
  "lubridate",      # Date handling
  "glue",           # String interpolation
  
  # Web scraping
  "rvest",          # HTML parsing
  "httr",           # HTTP requests
  "polite",         # Ethical scraping
  "jsonlite",       # JSON handling
  
  # Visualization
  "scales",         # Scale functions for ggplot2
  "patchwork",      # Combine plots
  "ggthemes",       # Additional themes
  
  # Data manipulation
  "broom"           # Tidy model outputs
)

optional_packages <- c(
  "did",            # Difference-in-differences (causal inference)
  "renv"            # Package version management
)

# ==============================================================================
# INSTALLATION FUNCTIONS
# ==============================================================================

#' Check if packages are installed
check_packages <- function(packages) {
  installed <- installed.packages()[, "Package"]
  missing <- packages[!packages %in% installed]
  
  list(
    installed = packages[packages %in% installed],
    missing = missing
  )
}

#' Install missing packages
install_missing_packages <- function(packages, quiet = FALSE) {
  if (length(packages) == 0) {
    return(invisible(NULL))
  }
  
  cat("\nInstalling", length(packages), "packages...\n")
  
  for (pkg in packages) {
    cat("  -", pkg, "... ")
    
    tryCatch({
      install.packages(pkg, quiet = quiet, repos = "https://cloud.r-project.org")
      cat("✓\n")
    }, error = function(e) {
      cat("✗ FAILED\n")
      warning(sprintf("Failed to install %s: %s", pkg, e$message))
    })
  }
}

# ==============================================================================
# PROJECT STRUCTURE
# ==============================================================================

#' Create project directory structure
setup_directories <- function() {
  dirs <- c(
    "data/raw/pricing",
    "data/raw/trade",
    "data/processed",
    "output/figures",
    "output/tables",
    "output/reports",
    "logs",
    "scripts"
  )
  
  cat("\nCreating project directories...\n")
  
  for (dir in dirs) {
    if (!dir.exists(dir)) {
      dir.create(dir, recursive = TRUE, showWarnings = FALSE)
      cat("  ✓ Created:", dir, "\n")
    } else {
      cat("  → Exists:", dir, "\n")
    }
  }
}

# ==============================================================================
# SYSTEM INFORMATION
# ==============================================================================

#' Print system information
print_system_info <- function() {
  cat("\n")
  cat("================================================================================\n")
  cat("SYSTEM INFORMATION\n")
  cat("================================================================================\n\n")
  
  cat("R Version:", R.version.string, "\n")
  cat("Platform:", R.version$platform, "\n")
  cat("Working Directory:", getwd(), "\n")
  cat("Locale:", Sys.getlocale("LC_TIME"), "\n")
  
  # Check if RStudio
  if (Sys.getenv("RSTUDIO") == "1") {
    cat("Environment: RStudio\n")
  } else {
    cat("Environment: R Console\n")
  }
  
  cat("\n")
}

# ==============================================================================
# VALIDATION
# ==============================================================================

#' Validate setup
validate_setup <- function() {
  cat("\n")
  cat("================================================================================\n")
  cat("VALIDATING SETUP\n")
  cat("================================================================================\n\n")
  
  # Check R version
  r_version <- as.numeric(paste(R.version$major, R.version$minor, sep = "."))
  if (r_version < 4.0) {
    warning("R version 4.0+ recommended. Current version: ", R.version.string)
  } else {
    cat("✓ R version OK (", R.version.string, ")\n", sep = "")
  }
  
  # Check required packages
  status <- check_packages(required_packages)
  
  if (length(status$missing) == 0) {
    cat("✓ All required packages installed\n")
  } else {
    warning("Missing required packages: ", paste(status$missing, collapse = ", "))
  }
  
  # Check optional packages
  opt_status <- check_packages(optional_packages)
  
  if (length(opt_status$installed) > 0) {
    cat("✓ Optional packages installed:", 
        paste(opt_status$installed, collapse = ", "), "\n")
  }
  
  if (length(opt_status$missing) > 0) {
    cat("ℹ Optional packages not installed:", 
        paste(opt_status$missing, collapse = ", "), "\n")
  }
  
  # Check directories
  required_dirs <- c("data/raw", "output", "scripts")
  missing_dirs <- required_dirs[!sapply(required_dirs, dir.exists)]
  
  if (length(missing_dirs) == 0) {
    cat("✓ Project structure OK\n")
  } else {
    warning("Missing directories: ", paste(missing_dirs, collapse = ", "))
  }
  
  cat("\n")
}

# ==============================================================================
# MAIN SETUP FUNCTION
# ==============================================================================

#' Main setup function
#' 
#' @param install_packages logical, whether to install missing packages
#' @param create_dirs logical, whether to create directory structure
#' @export
setup_environment <- function(install_packages = TRUE, create_dirs = TRUE) {
  
  # System info
  print_system_info()
  
  # Check current status
  status <- check_packages(required_packages)
  opt_status <- check_packages(optional_packages)
  
  cat("Package Status:\n")
  cat("  Required:", length(status$installed), "/", 
      length(required_packages), "installed\n")
  cat("  Optional:", length(opt_status$installed), "/", 
      length(optional_packages), "installed\n\n")
  
  # Install missing packages if requested
  if (install_packages && length(status$missing) > 0) {
    response <- readline(prompt = sprintf(
      "Install %d missing required packages? (y/n): ", 
      length(status$missing)
    ))
    
    if (tolower(response) == "y") {
      install_missing_packages(status$missing)
    }
  }
  
  # Install optional packages if requested
  if (install_packages && length(opt_status$missing) > 0) {
    response <- readline(prompt = sprintf(
      "Install %d optional packages? (y/n): ", 
      length(opt_status$missing)
    ))
    
    if (tolower(response) == "y") {
      install_missing_packages(opt_status$missing)
    }
  }
  
  # Create directories
  if (create_dirs) {
    setup_directories()
  }
  
  # Final validation
  validate_setup()
  
  cat("================================================================================\n")
  cat("SETUP COMPLETE!\n")
  cat("================================================================================\n\n")
  cat("Next steps:\n")
  cat("  1. Run: source('scripts/01_scrape_pricing.R')\n")
  cat("  2. Run: source('scripts/02_import_swa_data.R')\n")
  cat("  3. Run: source('scripts/03_descriptive_analysis.R')\n\n")
  
  invisible(NULL)
}

# ==============================================================================
# QUICK SETUP (Non-interactive)
# ==============================================================================

#' Quick setup for automated execution
quick_setup <- function() {
  # Install all packages without prompting
  status <- check_packages(c(required_packages, optional_packages))
  
  if (length(status$missing) > 0) {
    install_missing_packages(status$missing, quiet = TRUE)
  }
  
  # Create directories
  setup_directories()
  
  invisible(NULL)
}

# ==============================================================================
# EXECUTION
# ==============================================================================

# Run setup if executed directly (not sourced in interactive session)
if (!interactive()) {
  quick_setup()
} else {
  cat("Environment setup script loaded.\n")
  cat("Run setup_environment() to configure your project.\n")
  cat("Run quick_setup() for automated setup without prompts.\n\n")
}
