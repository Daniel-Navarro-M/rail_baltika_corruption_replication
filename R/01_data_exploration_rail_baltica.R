## =============================================================================
## Corruption Risk Patterns in Rail Baltica Procurement — Insights from EDZL data
## CEU | DOPP5673 Public Procurement Corruption and Analytics
## Authors: Paula Biša & Daniel Navarro
## Course: Data Analytics for Anti-Corruption in Public Procurement
## Instructor: Mihaly Fazekas
## =============================================================================
##
## TABLE OF CONTENTS  (RStudio: use the Document Outline / Ctrl+Shift+O)
## -----------------------------------------------------------------------------
##   I.    Setup                              — libraries, paths, data loading
##   II.   Pre-processing — NA plots          — missingness for IDs / controls / indicators
##   III.  Main descriptive statistics        — contracts, tenders, spending
##           - per year (LV vs EDZL)
##           - by procedure type
##           - by supply type
##           - unique buyers and suppliers
##   IV.   Exploratory Analysis Data preparation
##           - ID & bidder-name checks, lot-status filter
##           - Control variables (contract value, buyer type, NUTS,
##             supply type, market id, tender year)
##   V.    Indicator data preparation         — main plots in the article
##           - Single bidding, Bidder share, Procedure type,
##             Submission period, Decision period
##   VI.   Indicator validation               — flagging + validation regressions
##   VII.  CRI generation                     — joint validation + CRI score
##   VIII. Post-validation figures            — CRI histograms, indicators over time,
##                                              stacked CRI components
## -----------------------------------------------------------------------------


# Clean R environment
rm(list = ls())
gc()

# I. Setup ####

# Set the working directory to the rail_baltika_corruption/ project root.
# All paths below are RELATIVE to that root (data/, figures/, tables/, R/).
# When running interactively from RStudio, this auto-detects the project root
# from the location of the script (R/01_data_exploration_rail_baltica.R).
if (interactive() && requireNamespace("rstudioapi", quietly = TRUE) &&
    rstudioapi::isAvailable()) {
  setwd(dirname(dirname(rstudioapi::getActiveDocumentContext()$path)))
}
# If running non-interactively (Rscript), uncomment and edit the next line:
# setwd("path/to/rail_baltika_corruption")

# Load utility functions (extract_reg_summary, check_id_quality_df, etc.)
source("R/utility_functions.R")

## Library import ####

# List of required packages
packages <- c(
  "tidyverse",       # Core data manipulation and visualization (dplyr, tidyr, ggplot2, etc.)
  "readr",           # Fast import of CSV and text data
  "sandwich",        # Robust covariance matrix estimators for regression models
  "lmtest",          # Statistical tests and diagnostics for linear models
  "data.table",      # High-performance data manipulation and aggregation
  "ggplot2",         # Data visualization using the grammar of graphics
  "huxtable",        # Publication-quality tables (e.g., regression outputs)
  "estimatr",        # Robust and clustered standard errors for OLS and related models
  "naniar",          # Tools for handling and visualizing missing data
  "statar",          # Econometric tools for panel data and summary statistics
  "foreign",         # Import/export of datasets from other statistical software
  "benford.analysis",# Benford's Law tests for anomaly and fraud detection
  "stringr",         # Consistent, simple string manipulation functions
  "gridExtra",       # Arrange multiple grid-based plots (e.g., ggplot2 objects)
  "patchwork",       # Combine multiple ggplot2 plots into a single layout
  "cowplot",         # Enhanced ggplot2 themes and plot arrangements
  "scales",          # Scaling and formatting for ggplot2 axes (e.g., percent, log)
  "broom"            # Tidy model outputs for integration with ggplot2 or dplyr
)

# Install missing packages
# missing_packages <- packages[!(packages %in% installed.packages()[, "Package"])]
# if (length(missing_packages)) {
#   install.packages(missing_packages, dependencies = TRUE)
#}

# Load all packages
lapply(packages, library, character.only = TRUE)

## Data import ####

### Create Directories in country working directory ####
# dirs <- c(
#   "data/raw", "data/processed",
#   "tables",
#   "figures/pre-validation_figures","figures/mid-validation_figures", "figures/post-validation_figures"
# )
# sapply(file.path(".", dirs), dir.create, recursive = TRUE)


### Loading data ####
library(data.table)

years <- 2013:2026
countries <- c("lv")

base_path <- "./data/raw"

all_data <- list()


## ---- Loading Data from all years ----
# for (ctry in countries) {
#   for (yr in years) {
#     file_path <- sprintf("%s/data-%s-%d.csv", base_path, ctry, yr)
#     if (file.exists(file_path)) {
#       message("Loading: ", file_path)
#       tmp <- fread(
#         file_path,
#         header = TRUE,
#         keepLeadingZeros = TRUE,
#         encoding = "UTF-8",
#         stringsAsFactors = FALSE,
#         showProgress = TRUE,
#         na.strings = c("", "-", "NA"),
#         nThread = getDTthreads() - 1
#       )
#       tmp[, `:=`(country = ctry, year = yr)]
#       all_data[[paste0(ctry, "_", yr)]] <- tmp
#     } else {
#       warning("File not found: ", file_path)
#     }
#   }
# }
# 
# # Combine all
# HR_data <- rbindlist(all_data, use.names = TRUE, fill = TRUE)
# 
# rm(all_data)
# gc()

# # Preview result
# print(dim(HR_data))
# head(HR_data)
#
# ## Cleaning by filters and finding keywords


## ---- Cleaning the Country Data to the Markets where EDZL Participates ---- 
# setDT(HR_data)
# valid_cpv_markets <- c("03","09","14","15","16","18","19",
#                        "22","24","30","31","32","33","34","35","37",
#                        "38","39","41","42","43","44","45","48","50",
#                        "51","55","60","63","64","65","66","70",
#                        "71","72","73","75","76","77","79","80",
#                        "85","90","92","98")
# HR_data <- HR_data %>%
#   mutate(marketid = substr(tender_cpvs, 1, 2),
#          marketid = ifelse(is.na(marketid), "99", marketid),
#          marketid = ifelse(marketid %in% valid_cpv_markets, marketid, "99")) %>%
#   mutate(marketid = as.factor(marketid))
# 
# # Keep only the markets the company operates in
# company_markets <- c("73","45","32","66","71","79","72","70","64","34","90")
# 
# HR_data <- HR_data %>% 
#   filter(marketid %in% company_markets)
#
### ---- Filter the Buyer to EDZL ---- 
# buyer_ids <- c("LV_body_b8c478e864e447a9604ef6e9c70d91c8ba109e3d051e0ee2c9225d882578920f",
#                "EU_body_4401dec78bc29edcac02708c5e39599feddc78c69742c6a5b94ec1fe86e86737",
#                "EU_body_2c0dbc40508443cf9e43bfe18951aba1c83e886eb4b8c92c9d82ae53bc9610d5",
#                "EU_body_30de7e305831931da67dc5985621d5076a855b0b7fdccc46c144b3268817a51c")
# 
# 
# HR_data <- HR_data %>%
#   mutate(company_flag = ifelse(buyer_id %in% buyer_ids, 1, 0))
# 
# 
# search_cols <- c("buyer_name")
# search_cols <- search_cols[search_cols %in% names(HR_data)]
# if (length(search_cols) == 0) stop("No search columns found in HR_data.")
# library(stringi)
#
# HR_data[, buyer_name := {
#   x <- as.character(buyer_name)
#   x <- trimws(x)                     # remove leading/trailing spaces
#   x <- gsub("\\s+", " ", x)          # collapse multiple spaces
#   x <- tolower(x)                    # make consistent lowercase
#   x[is.na(x)] <- NA                  # keep NA as NA
#   x
# }]
# 
# # Optional: Save Flagged dataframe
# fwrite(HR_data, "./data/processed/HR_data_RailBaltica_filtered.csv")
# save(HR_data, file = "./data/processed/HR_data_RailBaltica_filtered.RData")
# 
# HR_data <- fread("./data/processed/HR_data_RailBaltica_filtered.csv",
#                  header = TRUE,
#                  keepLeadingZeros = TRUE,
#                  encoding = "UTF-8",
#                  stringsAsFactors = FALSE,
#                  showProgress = TRUE,
#                  na.strings = c("", "-", "NA"),
#                  nThread = getDTthreads() - 1)
#  
# 
## ---- Duplicated values ----
# HR_data$dup_flag <- duplicated(HR_data) | duplicated(HR_data, fromLast = TRUE)
# cat("\nPotential duplicates:", sum(HR_data$dup_flag), "\n")
# 
# ### Filters ####
# 
# HR_data <- HR_data %>%
#   dplyr::filter(tender_year >= 2014) %>% # Optional year-based filter
#   dplyr::filter(tender_year <= 2026) # Optional year-based filter
# 
# 
# find_diff_columns <- function(df) {
#   cols <- names(df)
# 
#   map_dfr(cols, function(c) {
#     other_cols <- setdiff(cols, c)
# 
#     df %>%
#       group_by(across(all_of(other_cols))) %>%
#       summarise(
#         group_size = n(),
#         n_distinct_c = n_distinct(.data[[c]]),
#         values_in_c = paste(sort(unique(.data[[c]])), collapse = " | "),
#         .groups = "drop"
#       ) %>%
#       filter(group_size > 1, n_distinct_c > 1) %>%
#       mutate(column_that_differs = c, .before = 1)
#   }) %>%
#     arrange(column_that_differs, desc(group_size))
# }
# 
# diff_summary <- find_diff_columns(HR_data)
# head(diff_summary)
# unique(diff_summary$column_that_differs)
# 
# df <- HR_data %>%
#   mutate(
#     tender_id = as.factor(tender_id),
#     lot_lotId = as.factor(lot_lotId)
#   )
# 
# df <- as.data.table(df)
# df <- df %>% select(-any_of(c("bid_row_nr", "bidder_row_nr")))
# df$dup_flag <- duplicated(df) | duplicated(df, fromLast = TRUE)
# cat("\nPotential duplicates:", sum(df$dup_flag), "\n")
# unique(df$dup_flag)
# # View(df[df$dup_flag == FALSE])
# 
## ---- Deduplicate by key ----
## keeping the row with most complete data and
## priority on having bid_price. Tie-breaker: higher/lower price.
# 
# dedupe_tenders <- function(dt,
#                            keys = c("tender_id", "lot_lotId"),
#                            priority_col = "bid_price",
#                            prefer_higher_price = TRUE,
#                            ignore_cols = c(keys, "bid_row_nr", "bidder_row_nr")) {
# 
#   stopifnot(all(keys %in% names(dt)))
#   stopifnot(priority_col %in% names(dt))
# 
#   # ensure data.table
#   setDT(dt)
# 
#   # Precompute price as numeric
#   dt[, price_num := suppressWarnings(as.numeric(get(priority_col)))]
# 
#   # Precompute completeness score only once
#   cols_to_check <- setdiff(names(dt), ignore_cols)
# 
#   dt[, comp_score := {
#     x <- dt[, ..cols_to_check]
#     # NA or empty? mark as FALSE
#     x <- lapply(x, function(col) !(is.na(col) | (col == "")))
#     # convert logical list to matrix efficiently
#     m <- do.call(cbind, x)
#     rowSums(m)
#   }]
# 
#   # Precompute has_price
#   dt[, has_price := !is.na(price_num)]
# 
#   # Order by priority within groups and take first
#   if (prefer_higher_price) {
#     dt <- dt[order(tender_id, lot_lotId, -has_price, -comp_score, -price_num)]
#   } else {
#     dt <- dt[order(tender_id, lot_lotId, -has_price, -comp_score, price_num)]
#   }
# 
#   # Get first row of each group
#   out <- dt[, .SD[1], by = keys]
# 
#   # Drop helper cols
#   out[, c("comp_score", "has_price", "price_num") := NULL]
# 
#   out[]
# }
# 
# diff_report <- df %>%
#   group_by(tender_id, lot_lotId) %>%
#   filter(n() > 1) %>%
#   summarise(across(everything(), ~ n_distinct(.) > 1), .groups = "drop")
# 
# # Columns with differences per group will be TRUE
# head(diff_report)
# 
# # Run the deduper
# best_df <- dedupe_tenders(df)
# 
# # Quick stats
# dup_groups <- df %>% count(tender_id, lot_lotId) %>% filter(n > 1)
# cat("Duplicate groups:", nrow(dup_groups),
#     " | rows before:", nrow(df),
#     " | rows after:", nrow(best_df),
#     " | rows dropped:", nrow(df) - nrow(best_df), "\n")
# 
# HR_data_backup <- HR_data
# 
# HR_data <- best_df
# 
# cat("HR_data updated:",
#     "rows before =", nrow(HR_data_backup),
#     "| rows after =", nrow(HR_data), "\n")


# save(HR_data, file = "./data/processed/market_level_data.RData.RData")

## market_level_data.RData is the data for the entire country. Filters by company flag = 1 

# ---- LOAD THE DATA (already pre-processed and cleaned) ---- #

load("./data/processed/market_level_data.RData")

HR_data$buyer_name
setDT(HR_data)
HR_data[, buyer_name := {
  x <- as.character(buyer_name)
  q <- '[\"“”„‟″‶〞]'
  s <- "[\'‘’‚‛]"
  x <- gsub(paste0(q, "+"), "", x)
  x <- gsub(paste0(s, "+"), "", x)
  x <- trimws(x)
  x <- gsub("\\s+", " ", x)
  x <- tolower(x)
  x[is.na(buyer_name)] <- NA
  x
}]

# II. Pre-processing — NA plots ####

## Define custom theme ####

custom_theme <- theme_minimal() +
  theme(
    panel.background = element_rect(fill = "white", colour = NA),  # Plot panel area
    plot.background = element_rect(fill = "white", colour = NA),   # Entire background
    panel.border = element_blank(),                                # Remove panel border
    legend.key = element_rect(colour = "white", fill = "white"),
    axis.text.x = element_text(angle = 0, vjust = 1.1, hjust = 1),  
    axis.title = element_text(size = 17),
    axis.text = element_text(size = 14),
    plot.title = element_text(size = 17),
    panel.grid.minor.x = element_blank(),
    legend.text = element_text(size = 16)
  )

## Missing share ####

### ID-s ####

# Check id quality in the data
id_quality <- check_id_quality_df(HR_data, "HR")
# View(id_quality)

# Check NA-s on the whole period
# 1/1. Overall missing data visualization
Missing_share_IDs_overall <- HR_data %>%
  select(buyer_id, bidder_id, buyer_name, bidder_name) %>%
  gg_miss_var(show_pct = TRUE) + 
  ylim(0, 100) +
  custom_theme +
  labs(title = "Missing Share of IDs - Overall")

Missing_share_IDs_overall
ggsave("figures/pre-validation_figures/01A_HR_TED_Missing_share_IDs_overall.png", plot = Missing_share_IDs_overall, width = 8, height = 6, dpi = 300)

Missing_share_IDs_EDZL <- HR_data %>% filter(company_flag == 1) %>%
  select(buyer_id, bidder_id, buyer_name, bidder_name, company_flag) %>%
  gg_miss_var(show_pct = TRUE) + 
  ylim(0, 100) +
  custom_theme +
  labs(title = "Missing Share of IDs - EDZL")

Missing_share_IDs_EDZL
ggsave("figures/pre-validation_figures/01A_HR_TED_Missing_share_IDs_EDZL.png", plot = Missing_share_IDs_EDZL, width = 8, height = 6, dpi = 300)

# Filter rows where bidder_name and bidder_id are NA
contracts_missing_bidder <- HR_data %>%
  filter(is.na(bidder_name) & is.na(bidder_id))

# View(contracts_missing_bidder)

### Control variables NA and Quality ####
# 2/1. Overall missing data visualization
Missing_share_Controls_overall <- HR_data %>%
  select(bid_price, bid_price_EUR, buyer_buyerType, buyer_nuts, tender_finalPrice, tender_supplyType, tender_year, tender_cpvs) %>%
  gg_miss_var(show_pct = TRUE) + 
  ylim(0, 100) +
  custom_theme +
  labs(title = "Missing Share of Control Variables - Overall")

Missing_share_Controls_overall

ggsave("figures/pre-validation_figures/02A_HR_TED_Missing_share_Controls_overall.png", plot = Missing_share_Controls_overall, width = 8, height = 6, dpi = 300)

## Control EDZL

Missing_share_Controls_EDZL <- HR_data %>% filter(company_flag == 1) %>%
  select(bid_price, bid_price_EUR, buyer_buyerType, buyer_nuts, tender_finalPrice, tender_supplyType, tender_year, tender_cpvs) %>%
  gg_miss_var(show_pct = TRUE) + 
  ylim(0, 100) +
  custom_theme +
  labs(title = "Missing Share of Control Variables - EDZL")

Missing_share_Controls_EDZL

ggsave("figures/pre-validation_figures/02A_HR_TED_Missing_share_Controls_edzl.png", plot = Missing_share_Controls_EDZL, width = 8, height = 6, dpi = 300)


### Indicator variables NA and Quality ####
# Overall missing data visualization

Missing_share_Indicators_overall <- HR_data %>%
  select(
    lot_bidsCount, # Single bidding 
    tender_supplyType, tender_year, # Buyer concentration
    tender_procedureType, # Procedure type
    tender_publications_firstCallForTenderDate, # No CFT
    tender_publications_firstCallForTenderDate, tender_bidDeadline, # Submission period
    tender_publications_firstdContractAwardDate, tender_awardDecisionDate, tender_contractSignatureDate, tender_bidDeadline, # Decision period
    bidder_country, tender_year, # Tax Haven
    tender_cpvs,  # Distinct market
    tender_supplyType, # Benford's law
  ) %>%
  gg_miss_var(show_pct = TRUE) + 
  ylim(0, 100) +
  custom_theme +
  labs(title = "Missing Share of Indicator Variables - Overall")

Missing_share_Indicators_overall
ggsave("figures/pre-validation_figures/03A_HR_TED_Missing_share_Indicators_overall.png", plot = Missing_share_Indicators_overall, width = 8, height = 6, dpi = 300)

## Review only for EDZL
Missing_share_Indicators_EDZL <- HR_data %>% filter(company_flag == 1) %>%
  select(
    lot_bidsCount, # Single bidding 
    tender_supplyType, tender_year, # Buyer concentration
    tender_procedureType, # Procedure type
    tender_publications_firstCallForTenderDate, # No CFT
    tender_publications_firstCallForTenderDate, tender_bidDeadline, # Submission period
    tender_publications_firstdContractAwardDate, tender_awardDecisionDate, tender_contractSignatureDate, tender_bidDeadline, # Decision period
    bidder_country, tender_year, # Tax Haven
    tender_cpvs,  # Distinct market
    tender_supplyType, # Benford's law
  ) %>%
  gg_miss_var(show_pct = TRUE) + 
  ylim(0, 100) +
  custom_theme +
  labs(title = "Missing Share of Indicator Variables - EDZL")

Missing_share_Indicators_EDZL
ggsave("figures/pre-validation_figures/03A_HR_TED_Missing_share_Indicators_edzl.png", plot = Missing_share_Indicators_EDZL, width = 8, height = 6, dpi = 300)

# III. Main descriptives ####
## Country and EDZL — contracts / tenders / spending ####

### Number of contracts, tenders and total contract value ####

# Create data sets
# 1. Number of contracts per year
dt <- as.data.table(HR_data)

# Make sure bid_price is numeric
dt[, bid_price_num := suppressWarnings(as.numeric(bid_price))]

# For each lot, pick ONE representative final price:
# rule: take the first non-NA; if all NA, keep NA
collapsed <- dt[, .(final_price = if (all(is.na(bid_price_num))) NA_real_ 
                    else na.omit(bid_price_num)[1]),
                by = lot_lotId]

# Sanity checks
n_unique <- uniqueN(dt$lot_lotId)
n_missing_after <- sum(is.na(collapsed$final_price))
n_non_missing <- nrow(collapsed) - n_missing_after

# Total sum across unique lots (ignoring remaining NAs)
total_value <- sum(collapsed$final_price, na.rm = TRUE)

# Print a quick summary
list(
  unique_lots = n_unique,
  lots_with_price = n_non_missing,
  lots_with_missing_price = n_missing_after,
  total_value_sum = total_value
)

HR_data$tender_year <- as.numeric(as.character(HR_data$tender_year))

### Country level

contracts_per_year <- HR_data %>%
  group_by(tender_year, lot_lotId) %>%
  dplyr::summarize(count = n_distinct(lot_lotId), .groups = "drop") %>%
  group_by(tender_year) %>%
  dplyr::summarize(unique_contracts = n(), .groups = "drop")

# 2. Number of tenders per year
tenders_per_year <- HR_data %>%
  group_by(tender_year) %>%
  dplyr::summarize(unique_tenders = n_distinct(tender_id), .groups = "drop")

# 3. Total spending per year
spending_per_year <- HR_data %>%
  group_by(tender_year) %>%
  dplyr::summarize(total_spending = sum(tender_finalPrice, na.rm = TRUE), .groups = "drop")

# 4. Total bid price per year
bid_price_per_year <- HR_data %>%
  group_by(tender_year) %>%
  dplyr::summarize(total_bid_price = sum(bid_price, na.rm = TRUE), .groups = "drop")

# Create the plots
# Plot 1A - Contracts per year
plot1A <- ggplot(contracts_per_year, aes(x = tender_year, y = unique_contracts)) +
  geom_bar(stat = "identity", fill = "#1CAD82") +
  geom_text(aes(label = unique_contracts), vjust = -0.5, size = 3.5, angle = 0) +
  scale_x_continuous(breaks = unique(spending_per_year$tender_year)) +
  custom_theme +
  labs(title = "Number of Contracts per Year",
       x = "Year",
       y = "Number of Contracts") +
  theme(plot.title = element_text(hjust = 0.5, face = "bold"),
        axis.text.x = element_text(angle = 45, hjust = 1))

# Plot 1B - Tenders per year
plot1B <- ggplot(tenders_per_year, aes(x = tender_year, y = unique_tenders)) +
  geom_bar(stat = "identity", fill = "#146244") +
  geom_text(aes(label = unique_tenders), vjust = -0.5, size = 3.5, angle = 0) +
  scale_x_continuous(breaks = unique(spending_per_year$tender_year)) +
  custom_theme +
  labs(title = "Number of Tenders per Year",
       x = "Year",
       y = "Number of Tenders") +
  theme(plot.title = element_text(hjust = 0.5, face = "bold"),
        axis.text.x = element_text(angle = 45, hjust = 1))

# Plot 1C - Total spending per year
plot1C <- ggplot(spending_per_year, aes(x = tender_year, y = total_spending / 1000000)) +
  geom_bar(stat = "identity", fill = "#F88600") +
  geom_text(aes(label = paste0(round(total_spending / 1000000, 1), "M")), 
            vjust = -0.5, size = 3.5, angle = 0) +
  scale_x_continuous(breaks = unique(spending_per_year$tender_year)) +
  custom_theme +
  labs(title = "Total Spending per Year",
       subtitle = "()",
       x = "Year",
       y = "Spending (Millions EUR)") +
  theme(plot.title = element_text(hjust = 0.5, face = "bold"),
        plot.subtitle = element_text(hjust = 0.5),
        axis.text.x = element_text(angle = 45, hjust = 1))
# Plot 1D - Total bid per year
plot1D <- ggplot(bid_price_per_year, aes(x = tender_year, y = total_bid_price / 1000000)) +
  geom_bar(stat = "identity", fill = "#F55500") +
  geom_text(aes(label = paste0(round(total_bid_price / 1000000, 1), "M")), 
            vjust = -0.5, size = 3.5, angle = 0) +
  scale_x_continuous(breaks = unique(bid_price_per_year$tender_year)) +
  custom_theme +
  labs(title = "Total Bid Price per Year",
       subtitle = "()",
       x = "Year",
       y = "Bid Price (Millions EUR)") +
  theme(plot.title = element_text(hjust = 0.5, face = "bold"),
        plot.subtitle = element_text(hjust = 0.5),
        axis.text.x = element_text(angle = 45, hjust = 1))



# Arrange the plots in a 2x2 grid
grid_arrangement <- grid.arrange(
  plot1A, plot1B, 
  plot1C, plot1D,
  ncol = 2
)

# Save plot
ggsave("figures/pre-validation_figures/04_HR_TED_main_descriptives.png", grid_arrangement, width = 12, height = 8, dpi = 300)

### EDZL level

contracts_per_year <- HR_data %>% filter(company_flag == 1) %>%
  group_by(tender_year, lot_lotId) %>%
  dplyr::summarize(count = n_distinct(lot_lotId), .groups = "drop") %>%
  group_by(tender_year) %>%
  dplyr::summarize(unique_contracts = n(), .groups = "drop")

# 2. Number of tenders per year
tenders_per_year <- HR_data %>% filter(company_flag == 1) %>%
  group_by(tender_year) %>%
  dplyr::summarize(unique_tenders = n_distinct(tender_id), .groups = "drop")

# 3. Total spending per year
spending_per_year <- HR_data %>% filter(company_flag == 1) %>%
  group_by(tender_year) %>%
  dplyr::summarize(total_spending = sum(tender_finalPrice, na.rm = TRUE), .groups = "drop")

bid_price_per_year <- HR_data %>% filter(company_flag == 1) %>%
  group_by(tender_year) %>%
  dplyr::summarize(total_bid_price = sum(bid_price, na.rm = TRUE), .groups = "drop")

# Create the plots
# Plot 1A - Contracts per year
plot1A <- ggplot(contracts_per_year, aes(x = tender_year, y = unique_contracts)) +
  geom_bar(stat = "identity", fill = "#1CAD82") +
  geom_text(aes(label = unique_contracts), vjust = -0.5, size = 3.5, angle = 0) +
  scale_x_continuous(breaks = unique(spending_per_year$tender_year)) +
  custom_theme +
  labs(title = "Number of Contracts per Year for EDZL",
       x = "Year",
       y = "Number of Contracts") +
  theme(plot.title = element_text(hjust = 0.5, face = "bold"),
        axis.text.x = element_text(angle = 45, hjust = 1))

# Plot 1B - Tenders per year
plot1B <- ggplot(tenders_per_year, aes(x = tender_year, y = unique_tenders)) +
  geom_bar(stat = "identity", fill = "#146244") +
  geom_text(aes(label = unique_tenders), vjust = -0.5, size = 3.5, angle = 0) +
  scale_x_continuous(breaks = unique(spending_per_year$tender_year)) +
  custom_theme +
  labs(title = "Number of Tenders per Year for EDZL",
       x = "Year",
       y = "Number of Tenders") +
  theme(plot.title = element_text(hjust = 0.5, face = "bold"),
        axis.text.x = element_text(angle = 45, hjust = 1))

# Plot 1C - Total spending per year
plot1C <- ggplot(spending_per_year, aes(x = tender_year, y = total_spending / 1000000)) +
  geom_bar(stat = "identity", fill = "#F88600") +
  geom_text(aes(label = paste0(round(total_spending / 1000000, 1), "M")), 
            vjust = -0.5, size = 3.5, angle = 0) +
  scale_x_continuous(breaks = unique(spending_per_year$tender_year)) +
  custom_theme +
  labs(title = "Total Spending per Year for EDZL",
       subtitle = "()",
       x = "Year",
       y = "Spending (Millions EUR)") +
  theme(plot.title = element_text(hjust = 0.5, face = "bold"),
        plot.subtitle = element_text(hjust = 0.5),
        axis.text.x = element_text(angle = 45, hjust = 1))

# Plot 1D - Total bid per year
plot1D <- ggplot(bid_price_per_year, aes(x = tender_year, y = total_bid_price / 1000000)) +
  geom_bar(stat = "identity", fill = "#F88600") +
  geom_text(aes(label = paste0(round(total_bid_price / 1000000, 1), "M")), 
            vjust = -0.5, size = 3.5, angle = 0) +
  scale_x_continuous(breaks = unique(bid_price_per_year$tender_year)) +
  custom_theme +
  labs(title = "Total Bid Price per Year for EDZL",
       subtitle = "()",
       x = "Year",
       y = "Bid Price (Millions EUR)") +
  theme(plot.title = element_text(hjust = 0.5, face = "bold"),
        plot.subtitle = element_text(hjust = 0.5),
        axis.text.x = element_text(angle = 45, hjust = 1))

# Arrange the plots in a 2x2 grid
grid_arrangement <- grid.arrange(
  plot1A, plot1B, 
  plot1C, plot1D,
  ncol = 2
)

# Save plot
ggsave("figures/pre-validation_figures/04_HR_TED_main_descriptives_EDZL.png", grid_arrangement, width = 12, height = 8, dpi = 300)


### By Procedure type: Number of contracts, tenders and total contract value ####
#### Stacked barchart showing all ####
# 1. Number of contracts per year per procedure type
contracts_per_year_proctype <- HR_data %>%
  group_by(tender_year, tender_procedureType, lot_lotId) %>%
  dplyr::summarize(count = n_distinct(lot_lotId), .groups = "drop") %>%
  group_by(tender_year, tender_procedureType) %>%
  dplyr::summarize(unique_contracts = n(), .groups = "drop")

# 2. Number of tenders per year per procedure type
tenders_per_year_proctype <- HR_data %>%
  group_by(tender_year, tender_procedureType) %>%
  dplyr::summarize(unique_tenders = n_distinct(tender_id), .groups = "drop")

# 3. Total spending per year per procedure type
spending_per_year_proctype <- HR_data %>%
  group_by(tender_year, tender_procedureType) %>%
  dplyr::summarize(total_spending = sum(tender_finalPrice, na.rm = TRUE), .groups = "drop")

# 4. Total bid value per year per procedure type
bidding_per_year_proctype <- HR_data %>%
  group_by(tender_year, tender_procedureType) %>%
  dplyr::summarize(total_bid = sum(bid_price, na.rm = TRUE), .groups = "drop")

# FACTOR ORDERING (for stacked plots)
# Reorder factor levels based on overall descending size to ensure largest categories are on bottom
proc_order_contracts <- contracts_per_year_proctype %>%
  group_by(tender_procedureType) %>%
  dplyr::summarize(total = sum(unique_contracts, na.rm = TRUE)) %>%
  arrange(total) %>%
  pull(tender_procedureType)

proc_order_tenders <- tenders_per_year_proctype %>%
  group_by(tender_procedureType) %>%
  dplyr::summarize(total = sum(unique_tenders, na.rm = TRUE)) %>%
  arrange(total) %>%
  pull(tender_procedureType)

proc_order_spending <- spending_per_year_proctype %>%
  group_by(tender_procedureType) %>%
  dplyr::summarize(total = sum(total_spending, na.rm = TRUE)) %>%
  arrange(total) %>%
  pull(tender_procedureType)

proc_order_bid <- bidding_per_year_proctype %>%
  group_by(tender_procedureType) %>%
  dplyr::summarize(total = sum(total_bid, na.rm = TRUE)) %>%
  arrange(total) %>%
  pull(tender_procedureType)

# Apply ordering to datasets for stacked plots
contracts_per_year_proctype$tender_procedureType <- factor(contracts_per_year_proctype$tender_procedureType, levels = proc_order_contracts)
tenders_per_year_proctype$tender_procedureType <- factor(tenders_per_year_proctype$tender_procedureType, levels = proc_order_tenders)
spending_per_year_proctype$tender_procedureType <- factor(spending_per_year_proctype$tender_procedureType, levels = proc_order_spending)
bidding_per_year_proctype$tender_procedureType <- factor(bidding_per_year_proctype$tender_procedureType, levels = proc_order_bid)

# Stacked Barcharts for the combined figure
# Plot 2A – Contracts per Year (stacked)
plot2A <- ggplot(contracts_per_year_proctype, aes(x = tender_year, y = unique_contracts, fill = tender_procedureType)) +
  geom_bar(stat = "identity", position = "stack") +
  scale_x_continuous(breaks = unique(spending_per_year$tender_year)) +
  custom_theme +
  labs(title = "Contracts per Year by Procedure Type", x = "Year", y = "Number of Contracts", fill = "Procedure Type") +
  theme(plot.title = element_text(hjust = 0.5, face = "bold"),
        axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "none")

# Plot 2B – Tenders per Year (stacked)
plot2B <- ggplot(tenders_per_year_proctype, aes(x = tender_year, y = unique_tenders, fill = tender_procedureType)) +
  geom_bar(stat = "identity", position = "stack") +
  scale_x_continuous(breaks = unique(spending_per_year$tender_year)) +
  custom_theme +
  labs(title = "Tenders per Year by Procedure Type", x = "Year", y = "Number of Tenders", fill = "Procedure Type") +
  theme(plot.title = element_text(hjust = 0.5, face = "bold"),
        axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "none")

# Plot 2C – Spending per Year (stacked)
plot2C <- ggplot(spending_per_year_proctype, aes(x = tender_year, y = total_spending / 1e6, fill = tender_procedureType)) +
  geom_bar(stat = "identity", position = "stack") +
  scale_x_continuous(breaks = unique(spending_per_year$tender_year)) +
  custom_theme +
  labs(title = "Spending per Year by Procedure Type", subtitle = "()",
       x = "Year", y = "Spending (Millions EUR)", fill = "Procedure Type") +
  theme(plot.title = element_text(hjust = 0.5, face = "bold"),
        plot.subtitle = element_text(hjust = 0.5),
        axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "none")

# Plot 2D – Bid price per Year (stacked)
plot2D <- ggplot(bidding_per_year_proctype, aes(x = tender_year, y = total_bid / 1e6, fill = tender_procedureType)) +
  geom_bar(stat = "identity", position = "stack") +
  scale_x_continuous(breaks = unique(spending_per_year$tender_year)) +
  custom_theme +
  labs(title = "Bid price per Year by Procedure Type", subtitle = "()",
       x = "Year", y = "Bid Price (Millions EUR)", fill = "Procedure Type") +
  theme(plot.title = element_text(hjust = 0.5, face = "bold"),
        plot.subtitle = element_text(hjust = 0.5),
        axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "none")


# Create plot with visible legend for extraction
legend_plot <- ggplot(spending_per_year_proctype, aes(x = tender_year, y = total_spending / 1e6, fill = tender_procedureType)) +
  geom_bar(stat = "identity", position = "stack") +
  labs(fill = "Procedure Type") +
  custom_theme +
  theme(legend.position = "right")

# Extract legend only
legend <- cowplot::get_legend(legend_plot)

# Combine original stacked plots with legend
main_descriptives_proctype <- grid.arrange(plot2A, plot2B, plot2C, plot2D, legend, ncol = 3)

# Check original combined plot
main_descriptives_proctype

# Save original combined plot
ggsave("figures/pre-validation_figures/05A_HR_TED_main_descriptives_by_proceduretype.png", 
       main_descriptives_proctype, width = 12, height = 8, dpi = 300)

#### Stacked barchart for EDZL ####
# 1. Number of contracts per year per procedure type
contracts_per_year_proctype <- HR_data %>% filter(company_flag ==1) %>%
  group_by(tender_year, tender_procedureType, lot_lotId) %>%
  dplyr::summarize(count = n_distinct(lot_lotId), .groups = "drop") %>%
  group_by(tender_year, tender_procedureType) %>%
  dplyr::summarize(unique_contracts = n(), .groups = "drop")

# 2. Number of tenders per year per procedure type
tenders_per_year_proctype <- HR_data %>% filter(company_flag ==1) %>%
  group_by(tender_year, tender_procedureType) %>%
  dplyr::summarize(unique_tenders = n_distinct(tender_id), .groups = "drop")

# 3. Total spending per year per procedure type
spending_per_year_proctype <- HR_data %>% filter(company_flag ==1) %>%
  group_by(tender_year, tender_procedureType) %>%
  dplyr::summarize(total_spending = sum(tender_finalPrice, na.rm = TRUE), .groups = "drop")

# 4. Total bid value per year per procedure type
bidding_per_year_proctype <- HR_data %>% filter(company_flag ==1) %>%
  group_by(tender_year, tender_procedureType) %>%
  dplyr::summarize(total_bid = sum(bid_price, na.rm = TRUE), .groups = "drop")

# FACTOR ORDERING (for stacked plots)
# Reorder factor levels based on overall descending size to ensure largest categories are on bottom
proc_order_contracts <- contracts_per_year_proctype %>%
  group_by(tender_procedureType) %>%
  dplyr::summarize(total = sum(unique_contracts, na.rm = TRUE)) %>%
  arrange(total) %>%
  pull(tender_procedureType)

proc_order_tenders <- tenders_per_year_proctype %>%
  group_by(tender_procedureType) %>%
  dplyr::summarize(total = sum(unique_tenders, na.rm = TRUE)) %>%
  arrange(total) %>%
  pull(tender_procedureType)

proc_order_spending <- spending_per_year_proctype %>%
  group_by(tender_procedureType) %>%
  dplyr::summarize(total = sum(total_spending, na.rm = TRUE)) %>%
  arrange(total) %>%
  pull(tender_procedureType)

proc_order_bid <- bidding_per_year_proctype %>%
  group_by(tender_procedureType) %>%
  dplyr::summarize(total = sum(total_bid, na.rm = TRUE)) %>%
  arrange(total) %>%
  pull(tender_procedureType)

# Apply ordering to datasets for stacked plots
contracts_per_year_proctype$tender_procedureType <- factor(contracts_per_year_proctype$tender_procedureType, levels = proc_order_contracts)
tenders_per_year_proctype$tender_procedureType <- factor(tenders_per_year_proctype$tender_procedureType, levels = proc_order_tenders)
spending_per_year_proctype$tender_procedureType <- factor(spending_per_year_proctype$tender_procedureType, levels = proc_order_spending)
bidding_per_year_proctype$tender_procedureType <- factor(bidding_per_year_proctype$tender_procedureType, levels = proc_order_bid)

# Stacked Barcharts for the combined figure
# Plot 2A – Contracts per Year (stacked)
plot2A <- ggplot(contracts_per_year_proctype, aes(x = tender_year, y = unique_contracts, fill = tender_procedureType)) +
  geom_bar(stat = "identity", position = "stack") +
  scale_x_continuous(breaks = unique(spending_per_year$tender_year)) +
  custom_theme +
  labs(title = "Contracts per Year by Procedure Type EDZL", x = "Year", y = "Number of Contracts", fill = "Procedure Type") +
  theme(plot.title = element_text(hjust = 0.5, face = "bold"),
        axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "none")

# Plot 2B – Tenders per Year (stacked)
plot2B <- ggplot(tenders_per_year_proctype, aes(x = tender_year, y = unique_tenders, fill = tender_procedureType)) +
  geom_bar(stat = "identity", position = "stack") +
  scale_x_continuous(breaks = unique(spending_per_year$tender_year)) +
  custom_theme +
  labs(title = "Tenders per Year by Procedure Type EDZL", x = "Year", y = "Number of Tenders", fill = "Procedure Type") +
  theme(plot.title = element_text(hjust = 0.5, face = "bold"),
        axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "none")

# Plot 2C – Spending per Year (stacked)
plot2C <- ggplot(spending_per_year_proctype, aes(x = tender_year, y = total_spending / 1e6, fill = tender_procedureType)) +
  geom_bar(stat = "identity", position = "stack") +
  scale_x_continuous(breaks = unique(spending_per_year$tender_year)) +
  custom_theme +
  labs(title = "Spending per Year by Procedure Type EDZL", subtitle = "()",
       x = "Year", y = "Spending (Millions EUR)", fill = "Procedure Type") +
  theme(plot.title = element_text(hjust = 0.5, face = "bold"),
        plot.subtitle = element_text(hjust = 0.5),
        axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "none")

# Plot 2D – Bid price per Year (stacked)
plot2D <- ggplot(bidding_per_year_proctype, aes(x = tender_year, y = total_bid / 1e6, fill = tender_procedureType)) +
  geom_bar(stat = "identity", position = "stack") +
  scale_x_continuous(breaks = unique(spending_per_year$tender_year)) +
  custom_theme +
  labs(title = "Bid price per Year by Procedure Type EDZL", subtitle = "()",
       x = "Year", y = "Bid Price (Millions EUR)", fill = "Procedure Type") +
  theme(plot.title = element_text(hjust = 0.5, face = "bold"),
        plot.subtitle = element_text(hjust = 0.5),
        axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "none")


# Create plot with visible legend for extraction
legend_plot <- ggplot(spending_per_year_proctype, aes(x = tender_year, y = total_spending / 1e6, fill = tender_procedureType)) +
  geom_bar(stat = "identity", position = "stack") +
  labs(fill = "Procedure Type") +
  custom_theme +
  theme(legend.position = "right")

# Extract legend only
legend <- cowplot::get_legend(legend_plot)

# Combine original stacked plots with legend
main_descriptives_proctype_edzl <- grid.arrange(plot2A, plot2B, plot2C, plot2D, legend, ncol = 3)

# Check original combined plot
main_descriptives_proctype_edzl

# Save original combined plot
ggsave("figures/pre-validation_figures/05A_HR_TED_main_descriptives_by_proceduretype_edzl.png", 
       main_descriptives_proctype_edzl, width = 12, height = 8, dpi = 300)



### Supply type: Number of contracts, tenders and total contract value ####
HR_data$tender_year <- as.numeric(as.character(HR_data$tender_year))
table(HR_data$tender_supplyType)

# Create datasets
# 1. Number of contracts per year per procedure type
contracts_per_year_supplytype <- HR_data %>%
  group_by(tender_year, tender_supplyType, lot_lotId) %>%
  dplyr::summarize(count = n_distinct(lot_lotId), .groups = "drop") %>%
  group_by(tender_year, tender_supplyType) %>%
  dplyr::summarize(unique_contracts = n(), .groups = "drop")

# 2. Number of tenders per year per procedure type
tenders_per_year_supplytype <- HR_data %>%
  group_by(tender_year, tender_supplyType) %>%
  dplyr::summarize(unique_tenders = n_distinct(tender_id), .groups = "drop")

# 3. Total spending per year per procedure type
spending_per_year_supplytype <- HR_data %>%
  group_by(tender_year, tender_supplyType) %>%
  dplyr::summarize(total_spending = sum(tender_finalPrice, na.rm = TRUE), .groups = "drop")

# 4. Total Bid Price per year per procedure type
bidding_per_year_supplytype <- HR_data %>%
  group_by(tender_year, tender_supplyType) %>%
  dplyr::summarize(total_bid = sum(bid_price, na.rm = TRUE), .groups = "drop")

# Reorder factor levels based on overall descending size to ensure largest categories are on bottom
supply_order_contracts <- contracts_per_year_supplytype %>%
  group_by(tender_supplyType) %>%
  dplyr::summarize(total = sum(unique_contracts, na.rm = TRUE)) %>%
  arrange(total) %>%
  pull(tender_supplyType)

supply_order_tenders <- tenders_per_year_supplytype %>%
  group_by(tender_supplyType) %>%
  dplyr::summarize(total = sum(unique_tenders, na.rm = TRUE)) %>%
  arrange(total) %>%
  pull(tender_supplyType)

supply_order_spending <- spending_per_year_supplytype %>%
  group_by(tender_supplyType) %>%
  dplyr::summarize(total = sum(total_spending, na.rm = TRUE)) %>%
  arrange(total) %>%
  pull(tender_supplyType)

supply_order_bid <- bidding_per_year_supplytype %>%
  group_by(tender_supplyType) %>%
  dplyr::summarize(total = sum(total_bid, na.rm = TRUE)) %>%
  arrange(total) %>%
  pull(tender_supplyType)

# Apply ordering
contracts_per_year_supplytype$tender_supplyType <- factor(contracts_per_year_supplytype$tender_supplyType, levels = supply_order_contracts)
tenders_per_year_supplytype$tender_supplyType <- factor(tenders_per_year_supplytype$tender_supplyType, levels = supply_order_tenders)
spending_per_year_supplytype$tender_supplyType <- factor(spending_per_year_supplytype$tender_supplyType, levels = supply_order_tenders)
bidding_per_year_supplytype$tender_supplyType <- factor(bidding_per_year_supplytype$tender_supplyType, levels = supply_order_bid)

library(scales)

# Plot 6A – Contracts per Year (stacked)
plot6A <- ggplot(contracts_per_year_supplytype, aes(x = tender_year, y = unique_contracts, fill = tender_supplyType)) +
  geom_bar(stat = "identity", position = "stack") +
  scale_x_continuous(breaks = unique(spending_per_year$tender_year)) +
  scale_y_continuous(labels = comma) +
  custom_theme +
  labs(title = "Contracts by Supply Type", x = "", y = "Number of Contracts", fill = "Supply Type") +
  theme(plot.title = element_text(hjust = 0.5, face = "bold"),
        # axis.text.x = element_text(angle = 0, hjust = 1),
        legend.position = "none"
  )

# Plot 6B – Tenders per Year (stacked)
plot6B <- ggplot(tenders_per_year_supplytype, aes(x = tender_year, y = unique_tenders, fill = tender_supplyType)) +
  geom_bar(stat = "identity", position = "stack") +
  scale_x_continuous(breaks = unique(spending_per_year$tender_year)) +
  scale_y_continuous(labels = comma) +
  custom_theme +
  labs(title = "Tenders by Supply Type", x = "", y = "Number of Tenders", fill = "Supply Type") +
  theme(plot.title = element_text(hjust = 0.5, face = "bold"),
        # axis.text.x = element_text(angle = 0, hjust = 1)
        legend.position = "none"
  )

# Plot 6C – Spending per Year (stacked)
plot6C <- ggplot(spending_per_year_supplytype, aes(x = tender_year, y = total_spending / 1e9, fill = tender_supplyType)) +
  geom_bar(stat = "identity", position = "stack") +
  scale_x_continuous(breaks = unique(spending_per_year$tender_year)) +
  custom_theme +
  labs(title = "Spending by Supply Type", x = "", y = "Spending (Billions SAR)", fill = "Supply Type") +
  theme(plot.title = element_text(hjust = 0.5, face = "bold"),
        # axis.text.x = element_text(angle = 0, hjust = 1),
        legend.position = "none")

# Plot 6D - Bid price per Year
plot6D <- ggplot(bidding_per_year_supplytype, aes(x = tender_year, y = total_bid / 1e9, fill = tender_supplyType)) +
  geom_bar(stat = "identity", position = "stack") +
  scale_x_continuous(breaks = unique(spending_per_year$tender_year)) +
  custom_theme +
  labs(title = "Bid Price by Supply Type", x = "", y = "Bid Price (Billions SAR)", fill = "Supply Type") +
  theme(plot.title = element_text(hjust = 0.5, face = "bold"),
        # axis.text.x = element_text(angle = 0, hjust = 1),
        legend.position = "none")

# Create plot with visible legend
legend_plot <- ggplot(spending_per_year_supplytype, aes(x = tender_year, y = total_spending / 1e9, fill = tender_supplyType)) +
  geom_bar(stat = "identity", position = "stack") +
  labs(fill = "Supply Type") +
  custom_theme +
  theme(legend.position = "right")

# Extract legend only
legend <- cowplot::get_legend(legend_plot)

# Combine plots with legend
main_descriptives_supplytype <- grid.arrange(plot6C, plot6D,legend, ncol = 3)

# Check plot
main_descriptives_supplytype

# Save plot
ggsave("figures/pre-validation_figures/06_HR_TED_main_descriptives_by_supplytype.png", 
       main_descriptives_supplytype, width = 12, height = 8, dpi = 300)


# Create datasets
# 1. Number of contracts per year per procedure type
contracts_per_year_supplytype <- HR_data %>% filter(company_flag == 1) %>%
  group_by(tender_year, tender_supplyType, lot_lotId) %>%
  dplyr::summarize(count = n_distinct(lot_lotId), .groups = "drop") %>%
  group_by(tender_year, tender_supplyType) %>%
  dplyr::summarize(unique_contracts = n(), .groups = "drop")

# 2. Number of tenders per year per procedure type
tenders_per_year_supplytype <- HR_data %>% filter(company_flag == 1) %>%
  group_by(tender_year, tender_supplyType) %>%
  dplyr::summarize(unique_tenders = n_distinct(tender_id), .groups = "drop")

# 3. Total spending per year per procedure type
spending_per_year_supplytype <- HR_data %>% filter(company_flag == 1) %>%
  group_by(tender_year, tender_supplyType) %>%
  dplyr::summarize(total_spending = sum(tender_finalPrice, na.rm = TRUE), .groups = "drop")

# 4. Total Bid Price per year per procedure type
bidding_per_year_supplytype <- HR_data %>% filter(company_flag == 1) %>%
  group_by(tender_year, tender_supplyType) %>%
  dplyr::summarize(total_bid = sum(bid_price, na.rm = TRUE), .groups = "drop")

# Reorder factor levels based on overall descending size to ensure largest categories are on bottom
supply_order_contracts <- contracts_per_year_supplytype %>%
  group_by(tender_supplyType) %>%
  dplyr::summarize(total = sum(unique_contracts, na.rm = TRUE)) %>%
  arrange(total) %>%
  pull(tender_supplyType)

supply_order_tenders <- tenders_per_year_supplytype %>%
  group_by(tender_supplyType) %>%
  dplyr::summarize(total = sum(unique_tenders, na.rm = TRUE)) %>%
  arrange(total) %>%
  pull(tender_supplyType)

supply_order_spending <- spending_per_year_supplytype %>%
  group_by(tender_supplyType) %>%
  dplyr::summarize(total = sum(total_spending, na.rm = TRUE)) %>%
  arrange(total) %>%
  pull(tender_supplyType)

supply_order_bid <- bidding_per_year_supplytype %>%
  group_by(tender_supplyType) %>%
  dplyr::summarize(total = sum(total_bid, na.rm = TRUE)) %>%
  arrange(total) %>%
  pull(tender_supplyType)

# Apply ordering
contracts_per_year_supplytype$tender_supplyType <- factor(contracts_per_year_supplytype$tender_supplyType, levels = supply_order_contracts)
tenders_per_year_supplytype$tender_supplyType <- factor(tenders_per_year_supplytype$tender_supplyType, levels = supply_order_tenders)
spending_per_year_supplytype$tender_supplyType <- factor(spending_per_year_supplytype$tender_supplyType, levels = supply_order_tenders)
bidding_per_year_supplytype$tender_supplyType <- factor(bidding_per_year_supplytype$tender_supplyType, levels = supply_order_bid)

library(scales)

# Plot 6A – Contracts per Year (stacked)
plot6A <- ggplot(contracts_per_year_supplytype, aes(x = tender_year, y = unique_contracts, fill = tender_supplyType)) +
  geom_bar(stat = "identity", position = "stack") +
  scale_x_continuous(breaks = unique(spending_per_year$tender_year)) +
  scale_y_continuous(labels = comma) +
  custom_theme +
  labs(title = "Contracts by Supply Type", x = "", y = "Number of Contracts", fill = "Supply Type") +
  theme(plot.title = element_text(hjust = 0.5, face = "bold"),
        # axis.text.x = element_text(angle = 0, hjust = 1),
        legend.position = "none"
  )

# Plot 6B – Tenders per Year (stacked)
plot6B <- ggplot(tenders_per_year_supplytype, aes(x = tender_year, y = unique_tenders, fill = tender_supplyType)) +
  geom_bar(stat = "identity", position = "stack") +
  scale_x_continuous(breaks = unique(spending_per_year$tender_year)) +
  scale_y_continuous(labels = comma) +
  custom_theme +
  labs(title = "Tenders by Supply Type", x = "", y = "Number of Tenders", fill = "Supply Type") +
  theme(plot.title = element_text(hjust = 0.5, face = "bold"),
        # axis.text.x = element_text(angle = 0, hjust = 1)
        legend.position = "none"
  )

# Plot 6C – Spending per Year (stacked)
plot6C <- ggplot(spending_per_year_supplytype, aes(x = tender_year, y = total_spending / 1e9, fill = tender_supplyType)) +
  geom_bar(stat = "identity", position = "stack") +
  scale_x_continuous(breaks = unique(spending_per_year$tender_year)) +
  custom_theme +
  labs(title = "Spending by Supply Type EDZL", x = "", y = "Spending (Billions SAR)", fill = "Supply Type") +
  theme(plot.title = element_text(hjust = 0.5, face = "bold"),
        # axis.text.x = element_text(angle = 0, hjust = 1),
        legend.position = "none")

# Plot 6D - Bid price per Year
plot6D <- ggplot(bidding_per_year_supplytype, aes(x = tender_year, y = total_bid / 1e9, fill = tender_supplyType)) +
  geom_bar(stat = "identity", position = "stack") +
  scale_x_continuous(breaks = unique(spending_per_year$tender_year)) +
  custom_theme +
  labs(title = "Bid Price by Supply Type EDZL", x = "", y = "Bid Price (Billions SAR)", fill = "Supply Type") +
  theme(plot.title = element_text(hjust = 0.5, face = "bold"),
        # axis.text.x = element_text(angle = 0, hjust = 1),
        legend.position = "none")

# Create plot with visible legend
legend_plot <- ggplot(spending_per_year_supplytype, aes(x = tender_year, y = total_spending / 1e9, fill = tender_supplyType)) +
  geom_bar(stat = "identity", position = "stack") +
  labs(fill = "Supply Type") +
  custom_theme +
  theme(legend.position = "right")

# Extract legend only
legend <- cowplot::get_legend(legend_plot)

# Combine plots with legend
main_descriptives_supplytype_edzl <- grid.arrange(plot6C, plot6D,legend, ncol = 3)

# Check plot
main_descriptives_supplytype_edzl

# Save plot
ggsave("figures/pre-validation_figures/06_HR_TED_main_descriptives_by_supplytype_edzl.png", 
       main_descriptives_supplytype, width = 12, height = 8, dpi = 300)


# Supply type Bid Price % of total spending
sum(HR_data[HR_data$tender_supplyType=="WORKS",]$bid_price, na.rm = T)/sum(HR_data$bid_price, na.rm = T) 
sum(HR_data[HR_data$tender_supplyType=="SUPPLIES",]$bid_price, na.rm = T)/sum(HR_data$bid_price, na.rm = T) 
sum(HR_data[HR_data$tender_supplyType=="SERVICES",]$bid_price, na.rm = T)/sum(HR_data$bid_price, na.rm = T) 

# Supply type Spending % from Total Spending
sum(HR_data[HR_data$tender_supplyType=="WORKS",]$tender_finalPrice, na.rm = T)/sum(HR_data$tender_finalPrice, na.rm = T) 
sum(HR_data[HR_data$tender_supplyType=="SUPPLIES",]$tender_finalPrice, na.rm = T)/sum(HR_data$tender_finalPrice, na.rm = T) 
sum(HR_data[HR_data$tender_supplyType=="SERVICES",]$tender_finalPrice, na.rm = T)/sum(HR_data$tender_finalPrice, na.rm = T) 

table(HR_data$tender_supplyType, useNA = "always")


### Unique buyers and suppliers ####
# Prepare histogram data (number of contracts per supplier and buyer)
supplier_contracts <- HR_data %>%
  count( name = "contract_count")

buyer_contracts <- HR_data %>%
  count( name = "contract_count")

# Plot 8A – Histogram of contracts per supplier
# Bin supplier contract counts
supplier_binned <- supplier_contracts %>%
  mutate(bin = cut(contract_count, breaks = c(0, 1, 2, 5, 10, 20, 50, 100, 1000, Inf),
                   labels = c("1", "2", "3–5", "6–10", "11–20", "21–50", "51–100", "101–1000", "1000+"),
                   right = TRUE)) %>%
  count(bin)


# Prepare yearly data for suppliers

suppliers_per_year <- HR_data %>% filter(company_flag ==1) %>%
  group_by(tender_year) %>%
  dplyr::summarize(unique_suppliers = n_distinct(bidder_id), .groups = "drop")

# Plot 8D – Unique suppliers per year
plot8D <- ggplot(suppliers_per_year, aes(x = tender_year, y = unique_suppliers)) +
  geom_bar(stat = "identity", fill = "#146244") +
  geom_text(aes(label = unique_suppliers), vjust = -0.5, size = 3.5, angle = 45) +
  custom_theme +
  labs(
    title = "Unique Suppliers per Year EDZL (IDs)",
    x = "Year",
    y = "Number of Suppliers"
  ) +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    axis.text.x = element_text(angle = 45, hjust = 1)
  )

# Combine all four into a 2x2 layout
plot8_final <- grid.arrange(plot8D, ncol = 1)

# Check plot
plot8_final

# Save plot
ggsave("figures/pre-validation_figures/08A_HR_TED_contracts_hist_and_unique_buyers_suppliers_ids_EDZL.png", plot8_final, width = 14, height = 10, dpi = 300)

# Clean-up 
rm(list = ls(pattern = "order|^plot|Missing|legend|main_desc|grid_arran|per_year|binned|_contracts|corr_|all_of"))

# Saving the data ####

# output_path <- paste0("./data/processed/Rail_Baltika_processed_filtered.RData")
# output_path
# save(HR_data, file = output_path)

# IV. Exploratory Analysis — Data preparation ####

### Check ID-s ####
(HR_data$bidder_id %>% is.na() %>% sum() / HR_data %>% nrow() * 100) %>% round(2) # 21.71%
(HR_data$buyer_id %>% is.na() %>% sum() / HR_data %>% nrow() * 100) %>% round(2) # 0%

head(HR_data$bidder_id, n = 10)
head(HR_data$buyer_id, n = 10)
head(HR_data, n = 10)

### Check bidder name for outliers ####

HR_data$bidder_name <- {
  x <- as.character(HR_data$bidder_name)
  x <- trimws(x)                          # remove leading/trailing spaces
  x <- gsub("\\s+", " ", x)               # collapse multiple spaces
  x <- gsub('"+', '"', x)                 # reduce multiple quotes to one
  x <- gsub('^"|"$', '', x)               # remove leading/trailing quotes
  x <- tolower(x)                         # make lowercase
  x[is.na(x)] <- NA                       # keep NA as NA
  x
}

HR_data$bidder_name
HR_data[, bidder_name := gsub('[^A-Za-zÀ-ž ]', '', bidder_name)]
HR_data[, bidder_name := trimws(bidder_name)]

## FILTER Awarded Preawarded and Cancelled
HR_data <- HR_data[lot_status %in% c("AWARDED", "PREAWARDED", "CANCELLED")]

lot_counts <- table(HR_data$lot_status)

ggplot(HR_data, aes(x = lot_status)) +
  geom_bar(fill = "#1CAD82") +
  geom_text(stat='count', aes(label=..count..), vjust=-0.5, size=5) +
  labs(title = "Lot Status Counts",
       x = "Lot Status",
       y = "Number of lots") +
  theme_minimal()

total_cancelled_value <- sum(HR_data$bid_price[HR_data$lot_status == "CANCELLED"], na.rm = TRUE)
print(total_cancelled_value)

HR_data <- HR_data[lot_status %in% c("AWARDED", "PREAWARDED")]

## Drop rows with missing Bidder Name
num_missing <- sum(is.na(HR_data$bidder_name))
cat("Number of missing bidder_name rows:", num_missing, "\n")
HR_data_clean <- HR_data[!is.na(HR_data$bidder_name), ]
print(nrow(HR_data))

# If a single bidder's name appears far more often than others, it is necessary to check whether this is because 'missing' is added as a separate buyer's name.
HR_data$bidder_name %>% table() %>% barplot()


tail(names(sort(table(HR_data$bidder_name))), 5)

# Compute frequency table for EDZL
EDZL_df <- filter(HR_data, company_flag ==1)
freq_table <- table(EDZL_df$bidder_name)

# Sort the frequency table in descending order
sorted_freq <- sort(freq_table, decreasing = TRUE)

# Get the top 5 values and their frequencies
top_values <- names(sorted_freq)[1:20]
top_frequencies <- sorted_freq[1:20]

# Display the top 5 values and frequencies
top_values_and_frequencies <- data.frame(Value = top_values, Frequency = top_frequencies)
print(top_values_and_frequencies)


top_bidders_by_spend <- HR_data %>%
  filter(!is.na(bidder_name)) %>%
  group_by(bidder_name) %>%
  summarise(
    total_final_price = sum(tender_finalPrice, na.rm = TRUE),
    n_contracts       = n(),
    n_with_price      = sum(!is.na(tender_finalPrice))
  ) %>%
  arrange(desc(total_final_price))

# View top 20
top20_spend <- top_bidders_by_spend %>% slice_head(n = 20)
print(top20_spend)


##🟠 Control variable data preparation ####

### Contract value ####
# Check missing rates of bid prices / tender value
(HR_data$bid_price %>% is.na() %>% sum() / HR_data %>% nrow() * 100) %>% round(2) #  14.5%
(HR_data$tender_finalPrice %>% is.na() %>% sum() / HR_data %>% nrow() * 100) %>% round(2) #  14.5%

# Create deciles
HR_data <- HR_data %>%
  mutate(bid_price = as.numeric(bid_price)) %>%
  group_by(tender_year) %>%
  mutate(ca_contract_value10 = xtile(bid_price, n = 10)) %>% # USER COMMENT: change bid_price to your proper variable name if needed
  ungroup()
HR_data$ca_contract_value10 = tidyr::replace_na(HR_data$ca_contract_value10, 99)
HR_data$ca_contract_value10 <- as.factor(HR_data$ca_contract_value10)

# Check table
HR_data$ca_contract_value10 %>% table(useNA = "ifany")

# 2 main checks:
HR_data$ca_contract_value10 %>% is.na() %>% sum() # Checking NA's - all coded as 99 
is.factor(HR_data$ca_contract_value10) # TRUE

# 0 missing & factorized --> No further action needed

### Buyer Type (for control) ####
# Check missing rate
(HR_data$buyer_buyerType %>% is.na() %>% sum() / HR_data %>% nrow() * 100) %>% round(2) # 0%

# Recode missing as 99
HR_data$buyer_type <- ifelse(is.na(HR_data$buyer_buyerType), 99, HR_data$buyer_buyerType)
HR_data$buyer_type_control <- ifelse(is.na(HR_data$buyer_type) | HR_data$buyer_type == "", 99, HR_data$buyer_type)
HR_data$buyer_type_control <- as.factor(HR_data$buyer_type_control)

# Check table
HR_data$buyer_type_control %>% table(useNA = "ifany")

# 2 main checks:
HR_data$buyer_type_control %>% is.na() %>% sum() # 0
is.factor(HR_data$buyer_type_control) # TRUE

# 0 missing & factorized --> No further action needed

### Buyer location - Always Latvia :) ####

# Check missing rate
(HR_data$buyer_nuts %>% is.na() %>% sum() / HR_data %>% nrow() * 100) %>% round(2) # 0%

# Get the first 2 characters
first_two <- substr(HR_data$buyer_nuts, 1, 2)

# Get the most common value
country_code <- names(sort(table(first_two), decreasing = TRUE))[1]

# Check 
country_code

# Replacing external buyers with EXT
HR_data <- HR_data %>% 
  mutate(
    buyer_nuts_control = ifelse(!startsWith(buyer_nuts, country_code), "EXT", buyer_nuts)
  )

# Check table
HR_data$buyer_nuts_control %>% table(useNA = "ifany")

# Create 2 digit buyer nuts
HR_data <- HR_data %>%
  mutate(buyer_nuts2_control = substr(buyer_nuts_control, 1, 4))

# Check table
HR_data$buyer_nuts2_control %>% table(useNA = "ifany")

# Combine HR0 and HR
HR_data$buyer_nuts2_control <- ifelse(HR_data$buyer_nuts2_control %in% c('HR0'), "HR", HR_data$buyer_nuts2_control )

# Coding missing values as "99"
HR_data$buyer_nuts2_control = tidyr::replace_na(HR_data$buyer_nuts2_control, "99")
is.factor(HR_data$buyer_nuts2_control)
HR_data$buyer_nuts2_control <- as.factor(HR_data$buyer_nuts2_control)

# Check table
HR_data$buyer_nuts2_control %>% table(useNA = "ifany")

# 2 main checks:
HR_data$buyer_nuts2_control %>% is.na() %>% sum() # 0
is.factor(HR_data$buyer_nuts2_control) # TRUE

# 0 missing & factorized --> No further action needed

### Tender Supply type ####
# Check missing rate
(HR_data$tender_supplyType %>% is.na() %>% sum() / HR_data %>% nrow() * 100) %>% round(2) # 1.19%

HR_data$tender_supplyType %>% table(useNA = "ifany")

# Recode missing as 99
HR_data$tender_supplyType_control <- ifelse(is.na(HR_data$tender_supplyType) | HR_data$tender_supplyType == "", 99, HR_data$tender_supplyType)
HR_data <- HR_data %>% mutate(tender_supplyType_control = as.factor(tender_supplyType_control))

# Check table
HR_data$tender_supplyType %>% table(useNA = "ifany")
HR_data$tender_supplyType_control %>% table(useNA = "ifany")

# 2 main checks:
HR_data$tender_supplyType_control %>% is.na() %>% sum() # 0
is.factor(HR_data$tender_supplyType_control) # TRUE

# 0 missing & factorised --> No further action needed


### Market ID ####

# Create marektid
HR_data <- HR_data %>% mutate(marketid = substr(HR_data$tender_cpvs, 1, 2))
HR_data$marketid <- ifelse(is.na(HR_data$marketid), 99, HR_data$marketid)

# Keep the correct markets

valid_cpv_markets <- c("03","09","14","15","16","18","19",
                       "22","24","30","31","32","33","34","35","37",
                       "38","39","41","42","43","44","45","48","50",
                       "51","55","60","63","64","65","66","70",
                       "71","72","73","75","76","77","79","80",
                       "85","90","92","98")

HR_data$marketid <- ifelse(HR_data$marketid %in% valid_cpv_markets, 
                           HR_data$marketid,
                           "99")

HR_data$marketid <- as.factor(HR_data$marketid)

# Check missing rate
(HR_data$marketid %>% is.na() %>% sum() / HR_data %>% nrow() * 100) %>% round(2) # 0%

# Check table
HR_data$marketid %>% table(useNA = "ifany")

# 2 main checks:
HR_data$marketid %>% is.na() %>% sum() # 0
is.factor(HR_data$marketid) # TRUE

# 0 missing & factorized --> No further action needed


### Market Distribution plot (Latvia vs EDZL) #####

#Distribution and spending by markets 
markets_data <- HR_data %>% 
  group_by(marketid) %>% 
  summarize(
    count = n(),
    total_volume_b = sum(tender_finalPrice, na.rm = TRUE) / 1e9
  ) %>%
  ungroup() %>%
  mutate(
    count_pct = count / sum(count) * 100,
    total_volume_pct = total_volume_b / sum(total_volume_b, na.rm = TRUE) * 100,
    total_volume_b = total_volume_b   # Keep for display if needed
  )

plot_markets_spending <- ggplot(markets_data, aes(x = fct_reorder(marketid, total_volume_pct), y = total_volume_pct)) +
  geom_bar(stat = "identity", position = "stack", fill = "#1CAD82") +
  geom_text(aes(label = paste0(round(total_volume_pct, 1), "%")), 
            hjust = -0.1, size = 3.5, color = "black") +
  scale_y_continuous(labels = comma) +
  coord_flip() +
  custom_theme +
  labs(
    title = "Percentage of spending by Market (Latvia)",
    x = "",
    y = "Percentage of Spending"
  ) +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    legend.position = "none",
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank()
  )

#Distribution and spending by markets on EDZL
markets_data_edzl <- HR_data %>% filter(company_flag ==1) %>%
  group_by(marketid) %>% 
  summarize(
    count = n(),
    total_volume_b = sum(tender_finalPrice, na.rm = TRUE) / 1e9
  ) %>%
  ungroup() %>%
  mutate(
    count_pct = count / sum(count) * 100,
    total_volume_pct = total_volume_b / sum(total_volume_b, na.rm = TRUE) * 100,
    total_volume_b = total_volume_b   # Keep for display if needed
  )

plot_markets_spending_edzl <- ggplot(markets_data_edzl, aes(x = fct_reorder(marketid, total_volume_pct), y = total_volume_pct)) +
  geom_bar(stat = "identity", position = "stack", fill = "#1CAD82") +
  geom_text(aes(label = paste0(round(total_volume_pct, 1), "%")), 
            hjust = -0.1, size = 3.5, color = "black") +
  scale_y_continuous(labels = comma) +
  coord_flip() +
  custom_theme +
  labs(
    title = "Percentage of spending by Market (EDZL)",
    x = "",
    y = "Percentage of Spending"
  ) +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    legend.position = "none",
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank()
  )

# For presentation 
plot_markets_EDZL <- grid.arrange(plot_markets_spending, plot_markets_spending_edzl, ncol = 2)
plot_markets_EDZL
ggsave("figures/pre-validation_figures/9_HR_TED_contracts_markets_EDZL.png", plot_markets_EDZL, width = 17, height = 8, dpi = 300)

### Tender distribution year (only control) ####

# Check the tender year again 

HR_data$tender_year %>% table(useNA = "ifany")
# We already filtered for 2014 to 2024

# Check missing rate
(HR_data$tender_year %>% is.na() %>% sum() / HR_data %>% nrow() * 100) %>% round(2) # 0%

# Check if tender_year is a factor variable
is.factor(HR_data$tender_year)

# Change to factor if it is not already
HR_data$tender_year <- as.factor(HR_data$tender_year)
is.factor(HR_data$tender_year)

# Check table
HR_data$tender_year %>% table(useNA = "ifany")

# 2 main checks:
HR_data$tender_year %>% is.na() %>% sum() # 0
is.factor(HR_data$tender_year) # TRUE

# 0 missing & factorized --> No further action needed
### Final list of viable control variables ####

table(HR_data$ca_contract_value10, useNA = "always")
table(HR_data$buyer_type_control , useNA = "always")
table(HR_data$buyer_nuts2_control , useNA = "always")
table(HR_data$tender_supplyType_control, useNA = "always")
table(HR_data$tender_year , useNA = "always")
table(HR_data$marketid, useNA = "always")

controls <- "ca_contract_value10 + buyer_type_control + tender_supplyType_control + tender_year + marketid"

# V. Indicator data preparation — main plots in the article ####

### Single bidding ####
mean(HR_data$lot_bidsCount, na.rm = T)
is.numeric(HR_data$lot_bidsCount)
summary(HR_data$lot_bidsCount, na.rm = T)

hist(HR_data$lot_bidsCount[HR_data$lot_bidsCount <= 12],
     breaks = 12,             # number of bins
     col = "#1CAD82",         # fill color
     border = "white",        # border color
     main = "Distribution of number of bids for tender (Latvia)",
     xlab = "Number of Bids",
     ylab = "Frequency")

hist(EDZL_df$lot_bidsCount[HR_data$lot_bidsCount <= 13],
     breaks = 13,             # number of bins
     col = "#1CAD82",         # fill color
     border = "white",        # border color
     main = "Distribution of number of bids for tender (EDZL)",
     xlab = "Number of Bids",
     ylab = "Frequency")

# Average bids count by procedure type
# Averages
tapply(HR_data$lot_bidsCount, HR_data$tender_procedureType, mean, na.rm = TRUE)
# Range
tapply(HR_data$lot_bidsCount, HR_data$tender_procedureType, range, na.rm = TRUE)

HR_data <- HR_data %>% 
  mutate(lot_bidsCount = ifelse((lot_bidsCount > 50) & !is.na(lot_bidsCount), 50, lot_bidsCount))

### Bidder Share ####
# Bidder share = the share of a supplier within the buyer's total procurement spending - annual 

# Calculate annual buyer spending
HR_data <- HR_data %>% group_by(buyer_id, tender_year) %>%
  mutate(
    yearly_buyer_spending = ifelse(
      !is.na(buyer_name) & !is.na(buyer_id) & !is.na(tender_year),
      sum(tender_finalPrice, na.rm=TRUE), NA
    )
  ) %>%
  ungroup()

# Calculate annual buyer-bidder pair spending
HR_data <- HR_data %>% group_by(bidder_id, buyer_id, tender_year) %>%
  mutate(
    yearly_buyer_bidder_pair_spending = ifelse(
      !is.na(buyer_name) & !is.na(buyer_id) & !is.na(tender_year) & 
        !is.na(bidder_name) & !is.na(bidder_id),
      sum(tender_finalPrice,na.rm=TRUE), NA
    )
  ) %>% ungroup()

# This next step is added as yearly_buyer_spending has 0 values in some cases. 
# As yearly_buyer_bidder_pair_spending is always 0 in these cases this does not affect the outcome, but enables the code to run without error
HR_data <- HR_data %>%
  mutate(
    yearly_buyer_spending = ifelse(
      yearly_buyer_spending == 0,
      .00000000000000000001, yearly_buyer_spending
    )
  ) # USER COMMENT: The next line of code (dividing with yearly_buyer_spending) does not work when yearly_buyer_spending = 0

# Calculate the share spent by a buyer with each supplier per year
HR_data <- HR_data %>% 
  mutate(
    bidder_contract_value_share_in_yearly_buyer_spending = 
      yearly_buyer_bidder_pair_spending / 
      yearly_buyer_spending
  )

hist(HR_data$bidder_contract_value_share_in_yearly_buyer_spending,
     breaks = 30,             # number of bins
     col = "#1CAD82",         # fill color
     border = "white",        # border color
     main = "Bidder contract share in a yearly buyer spending (Latvia)",
     xlab = "Number of Bids",
     ylab = "Frequency")

hist(EDZL_df$bidder_contract_value_share_in_yearly_buyer_spending,
     breaks = 30,             # number of bins
     col = "#1CAD82",         # fill color
     border = "white",        # border color
     main = "Bidder contract share in a yearly buyer spending (EDZL)",
     xlab = "Number of Bids",
     ylab = "Frequency")

full_dependence <- HR_data %>%
  filter(bidder_contract_value_share_in_yearly_buyer_spending == 1) %>%
  select(
    buyer_name,
    bidder_name,
    tender_year,
    yearly_buyer_spending,
    yearly_buyer_bidder_pair_spending
  ) %>%
  distinct()

full_dependence


full_dependence_edzl <- HR_data %>% filter(company_flag == 1) %>%
  filter(bidder_contract_value_share_in_yearly_buyer_spending == 1) %>%
  select(
    buyer_name,
    bidder_name,
    tender_year,
    yearly_buyer_spending,
    yearly_buyer_bidder_pair_spending
  ) %>%
  distinct()

full_dependence_edzl


# Based on previous experience, it seems that the 4 contracts is a good threshold
# The aim here is to exclude small buyers where the indicator with show high shares because we only observe fewer contracts per year
# USER COMMENT: Change 4 to lower numbers if data loss becomes too high
# Chose contract_threshold
contract_threshold_buyers <-  3

# Buyer-Bidder-year level
HR_data$corr_bidder_share <- HR_data$bidder_contract_value_share_in_yearly_buyer_spending
HR_data <- HR_data %>% 
  mutate(
    corr_bidder_share_filt = ifelse(
      !is.na(bidder_name) & !is.na(bidder_id) & 
        !is.na(bidder_contract_value_share_in_yearly_buyer_spending) &
        buyer_yearly_number_of_contracts >= contract_threshold_buyers,
      bidder_contract_value_share_in_yearly_buyer_spending, NA
    )
  )

hist1 <- ggplot(HR_data, aes(x = corr_bidder_share)) +
  geom_histogram(fill = "#1CAD82", color = "white") +
  labs(
    x = "Bidder Share",
    y = "Count"
  ) +
  custom_theme
hist2 <- ggplot(HR_data, aes(x = corr_bidder_share_filt)) +
  geom_histogram(fill = "#1CAD82", color = "white") +
  labs(
    x = "Bidder Share (Filtered)",
    y = "Count"
  ) +
  custom_theme

hist_final <- grid.arrange(hist1, hist2, ncol = 2)

# Check plot
hist_final
ggsave("figures/pre-validation_figures/11_TED_HR_Bidder_share_Histogram.png", hist_final, width = 14, height = 10, dpi = 300)

# Based on previous experience, it seems that the 4 contracts is a good threshold
# The aim here is to exclude small buyers where the indicator with show high shares because we only observe fewer contracts per year
# USER COMMENT: Change 2 to lower numbers if data loss becomes too high

### Procedure type ####
# Checking frequencies
HR_data$tender_procedureType %>% table(useNA = "ifany")
HR_data$tender_procedureType %>% is.factor()

# Coding missing as a new category
HR_data <- HR_data %>% 
  mutate(
    tender_procedureType = ifelse(
      is.na(tender_procedureType) | tender_procedureType == "",
      9,
      tender_procedureType
    )
  )

# Creating a  factor variable from tender_procedureType
# Convert the 'tender_procedureType' column to a factor with open as the reference category
HR_data <- HR_data %>% mutate(
  tender_procedureType_openasref = relevel(as.factor(tender_procedureType), ref = "OPEN")
)

# Checks to see if it worked
HR_data$tender_procedureType_openasref %>% table(useNA = "ifany")
HR_data$tender_procedureType_openasref %>% is.factor()

### Advertisement/Submission period ####
(HR_data$tender_publications_firstCallForTenderDate %>% is.na() %>% sum() / HR_data %>% nrow() * 100) %>% round(2) # 6.57%
(HR_data$tender_bidDeadline %>% is.na() %>% sum() / HR_data %>% nrow() * 100) %>% round(2) # 6.85%

HR_data <- HR_data %>% 
  #fixing dates
  mutate(tender_bidDeadline=lubridate::as_date(HR_data$tender_bidDeadline)) %>% 
  mutate(tender_publications_firstCallForTenderDate=lubridate::as_date(tender_publications_firstCallForTenderDate)) %>% 
  #calculating difference in dates
  mutate(subm_p_days=tender_bidDeadline-tender_publications_firstCallForTenderDate) %>%  # USER COMMENT: Check cri_definitions for the exact start and end date variables
  mutate(subm_p_days=as.numeric(subm_p_days)) %>% 
  mutate(subm_p_days=ifelse(is.na(tender_bidDeadline)|is.na(tender_publications_firstCallForTenderDate),NA,subm_p_days))

(HR_data$subm_p_days %>% is.na() %>% sum() / HR_data %>% nrow() * 100) %>% round(2) # X.X%

#cap submission period to 1 year:
HR_data <- HR_data %>%
  mutate(subm_p_days=ifelse(subm_p_days>365,NA,subm_p_days)) %>%
  mutate(subm_p_days=ifelse(subm_p_days<0,NA,subm_p_days))

summary(HR_data$subm_p_days)
mean(HR_data$subm_p_days, na.rm = T)
hist(HR_data$subm_p_days)
hist(HR_data$subm_p_days[HR_data$subm_p_days <= 50],
     breaks = 50,             # number of bins
     col = "#1CAD82",         # fill color
     border = "white",        # border color
     main = "Distribution of Submition Period (Days) Latvia",
     xlab = "Submission Period (Days)",
     ylab = "Frequency")

hist(EDZL_df$subm_p_days[EDZL_df$subm_p_days <= 50],
     breaks = 10,             # number of bins
     col = "#1CAD82",         # fill color
     border = "white",        # border color
     main = "Distribution of Submition Period (Days) EDZL",
     xlab = "Submission Period (Days)",
     ylab = "Frequency")

# Average submission period by procedure type
# Averages
tapply(HR_data$subm_p_days, HR_data$tender_procedureType, mean, na.rm = TRUE)
# Range
tapply(HR_data$subm_p_days, HR_data$tender_procedureType, range, na.rm = TRUE)

### Decision period ####
# Check missing rates
(HR_data$tender_bidDeadline %>% is.na() %>% sum() / HR_data %>% nrow() * 100) %>% round(2) # 6.85%
(HR_data$tender_awardDecisionDate %>% is.na() %>% sum() / HR_data %>% nrow() * 100) %>% round(2) # 20.61%
(HR_data$tender_contractSignatureDate %>% is.na() %>% sum() / HR_data %>% nrow() * 100) %>% round(2) # 91.68%
(HR_data$tender_publications_firstdContractAwardDate %>% is.na() %>% sum() / HR_data %>% nrow() * 100) %>% round(2) # 0%

# Impute award date
HR_data <- HR_data %>% 
  mutate(
    tender_imputed_award_date = ifelse(
      !is.na(tender_publications_firstdContractAwardDate),
      tender_publications_firstdContractAwardDate,
      ifelse(
        !is.na(tender_awardDecisionDate),
        tender_awardDecisionDate,
        ifelse(
          !is.na(tender_contractSignatureDate),
          tender_contractSignatureDate,
          NA
        )
      )
    )
  )

# Check if it improved
(HR_data$tender_imputed_award_date %>% is.na() %>% sum() / HR_data %>% nrow() * 100) %>% round(2) # X.X%

# Create dec_p_days
HR_data <- HR_data %>% 
  mutate(tender_bidDeadline=lubridate::as_date(tender_bidDeadline)) %>% 
  mutate(tender_imputed_award_date=lubridate::as_date(tender_imputed_award_date)) %>% 
  mutate(dec_p_days=tender_imputed_award_date-tender_bidDeadline) %>% # USER COMMENT: Check cri_definitions for the exact start and end date variables
  mutate(dec_p_days=as.numeric(dec_p_days)) %>% 
  mutate(dec_p_days=ifelse(dec_p_days<=0, NA, dec_p_days)) 

EDZL_df <- EDZL_df %>% 
  mutate(tender_bidDeadline=lubridate::as_date(tender_bidDeadline)) %>% 
  mutate(tender_imputed_award_date=lubridate::as_date(tender_imputed_award_date)) %>% 
  mutate(dec_p_days=tender_imputed_award_date-tender_bidDeadline) %>% # USER COMMENT: Check cri_definitions for the exact start and end date variables
  mutate(dec_p_days=as.numeric(dec_p_days)) %>% 
  mutate(dec_p_days=ifelse(dec_p_days<=0, NA, dec_p_days)) 

# removing extremely high values
HR_data <- HR_data %>%
  mutate(dec_p_days=ifelse(dec_p_days>730, NA, dec_p_days)) 
EDZL_df <- EDZL_df %>%
  mutate(dec_p_days=ifelse(dec_p_days>730, NA, dec_p_days)) 


summary(HR_data$dec_p_days)
mean(HR_data$dec_p_days, na.rm = T)
hist(HR_data$dec_p_days)
hist(HR_data$dec_p_days,
     breaks = 50,             # number of bins
     col = "#1CAD82",         # fill color
     border = "white",        # border color
     main = "Distribution of Decision Period (Days) Latvia",
     xlab = "Decision Period (Days)",
     ylab = "Frequency")

hist(EDZL_df$dec_p_days,
     breaks = 20,             # number of bins
     col = "#1CAD82",         # fill color
     border = "white",        # border color
     main = "Distribution of Decision Period (Days) EDZL",
     xlab = "Decision Period (Days)",
     ylab = "Frequency")
# Average decision period by procedure type
# Averages
tapply(HR_data$dec_p_days, HR_data$tender_procedureType, mean, na.rm = TRUE)
# Range
tapply(HR_data$dec_p_days, HR_data$tender_procedureType, range, na.rm = TRUE)


# Saving the data ####
output_path <- paste0("./data/processed/market_level_data.RData")
# output_path
# save(HR_data, buyers_proc_summary, controls, file = output_path)


# VI. Indicator validation ####

load(file = output_path)

# Country specific list: HR
controls <- "ca_contract_value10 + buyer_type_control +  tender_supplyType_control + tender_year + marketid + company_flag" # buyer_nuts2_control + excluding as it only has Latvia

##🟠 Single bidding - corr_singleb_cri ####

HR_data <- HR_data %>% 
  mutate(corr_singleb_cri = ifelse(lot_bidsCount  == 1, 1, 0)) %>% 
  mutate(corr_singleb_cri = ifelse(is.na(lot_bidsCount ), NA, corr_singleb_cri)) %>%
  mutate(corr_singleb_cri=as.factor(corr_singleb_cri))
table(HR_data$corr_singleb_cri, useNA = "ifany")

HR_data <- HR_data %>% 
  mutate(corr_singleb = corr_singleb_cri)
### Table with single bidder (check on RailBaltika)

##🟠 Non open procedure type - corr_proc_reg ####
### step 1: Run flagging regression ####
# Fit logistic regression model
corr_proc_flagging_reg <- glm(
  as.formula(paste("corr_singleb_cri ~ tender_procedureType_openasref + ", controls)),
  data = HR_data, 
  family = binomial
)

# Get summary results
extract_reg_summary(corr_proc_flagging_reg)
summary(corr_proc_flagging_reg)$coefficients

### step 2: Create variable for CRI calculation (corr_*) ####
#### step 2.1 make corr_* variable coded as positive significant categories - 1, others: 0 (USER COMMENT: sometimes there is an 0.5) ####
corr_proc_high_risk <- c("NEGOTIATED_WITHOUT_PUBLICATION", "OTHER", "OUTRIGHT_AWARD") 

all_proc_types <- unique(HR_data$tender_procedureType)
corr_proc_low_risk <- setdiff(all_proc_types, c(corr_proc_high_risk))

HR_data <- HR_data %>% 
  mutate(corr_proc_reg = ifelse(tender_procedureType %in% corr_proc_high_risk, 1, 0)) %>% 
  mutate(corr_proc_reg = ifelse(tender_procedureType == "9", 9, corr_proc_reg)) %>% 
  mutate(corr_proc_reg=as.factor(corr_proc_reg)) # USER COMMENT: Use corr_proc_reg when running the validation regressions (so you can check if missing proc types are correlating significantly with single bidding or not). Same logic applies to all the individual indicators.

table(HR_data$corr_proc_reg, useNA = "ifany") 

#### step 2.2 keep missing corr_* as 9 - make 2 variables one with 9-s (corr_*) and one without 9-s (corr_*_cri) ####
HR_data <- HR_data %>% 
  mutate(corr_proc_cri = ifelse(tender_procedureType %in% corr_proc_high_risk, 1, 0)) %>%
  mutate(corr_proc_cri = ifelse(tender_procedureType == "9", NA, corr_proc_cri)) %>% 
  mutate(corr_proc_cri=as.factor(corr_proc_cri)) # USER COMMENT: Use corr_proc_cri when calculating CRI. Same logic applies to all the individual indicators.

table(HR_data$corr_proc_cri, useNA = "ifany") 

### step 3: Run validation regressions ####
# Fit logistic regression model
corr_proc_valid_reg <- glm(
  as.formula(paste("corr_singleb_cri ~ corr_proc_reg + ", controls)),
  data = HR_data, 
  family = binomial
)

# Get coefficient estimates
extract_reg_summary(corr_proc_valid_reg)

# Check percentage of data flagged
nrow(HR_data[HR_data$corr_proc_cri==1,])/nrow(HR_data) * 100

# 40.35% of the contracts - ok
# No risk: 
corr_proc_low_risk
# High risk: 
corr_proc_high_risk

### step 4: Add corr_proc_reg to the list of previously_validated_indicators ####
previously_validated_indicators <- "corr_proc_reg + "


##🟠 Submission period - corr_submp_reg  ####

### step 0: Visualise submission period by corr_proc_reg ####
submp_proc_hist <- HR_data %>%
  dplyr::filter(subm_p_days<=50) %>% # May remove if the distribution seems to be truncated
  ggplot(aes(x = subm_p_days, fill = corr_proc_reg,  colour = corr_proc_reg)) +
  geom_histogram(alpha = 0.5, position = "identity") +
  scale_y_continuous(labels = scales::comma) +
  labs(x = "Submission period",
       y = "Number of contracts") +
  custom_theme +
  theme(
    #legend.title = element_blank(),
    #text = element_text(size = 30),
    axis.text.x = element_text(vjust = 1.1, hjust=1)
  ) # USER COMMENT: If the distribution is bimodal by procedure type, follow the approach taken in the RO CRI validation found in the FALCON github folder

# Check plot
submp_proc_hist

# Save plot
ggsave("figures/mid-validation_figures/05_HR_TED_submp_proc_hist.png", submp_proc_hist, width = 14, height = 10, dpi = 300)

# Advertisment period is only availble for the corr_proc == 0 sample 

### step 1: Run flagging regression ####
#### step 1.1 Iterating on quantiles used ####
HR_data <- HR_data %>%
  mutate(
    subm_p_quantiles = ifelse(!is.na(bidder_id ), ntile(subm_p_days, n = 10), NA)
  )

HR_data <- HR_data %>% mutate(subm_p_quantiles = ifelse(is.na(subm_p_days), 99, subm_p_quantiles))
HR_data$subm_p_quantiles <- factor(HR_data$subm_p_quantiles, ordered=FALSE)
table(HR_data$subm_p_quantiles)

# Determining reference category
HR_data$subm_p_days %>% as.numeric() %>% mean(na.rm = T) #21.1
HR_data$subm_p_days %>% as.numeric() %>% median(na.rm = T) #319
as.numeric(names(which.max(table(na.omit(HR_data$subm_p_days))))) #Mode: 28

submp_reference <- HR_data %>%
  dplyr::filter(subm_p_quantiles != 99) %>% 
  group_by(subm_p_quantiles) %>% dplyr::summarize(n(), mean(subm_p_days,na.rm = TRUE), min(subm_p_days,na.rm = TRUE), max(subm_p_days,na.rm = TRUE))

# submp_reference %>% View()

# The median submission period is 19, and it falls in the 4th group and 5th group (10 Deciles)
# The mode submission period is 11, and it falls in the 2nd group (10 Deciles)

HR_data <- HR_data %>% mutate(subm_p_quantiles=relevel(subm_p_quantiles, ref = 5))

#### step 1.2 Run flagging regression ####
corr_submp_flagging_reg <- glm(
  as.formula(paste("corr_singleb_cri ~ subm_p_quantiles + ", previously_validated_indicators, controls)),
  data = HR_data, 
  family = binomial
)

# Get summary results
# extract_reg_summary(corr_submp_flagging_reg)
print(extract_reg_summary(corr_submp_flagging_reg)$main_coefficients, n = Inf)
# seems like 10 and 99 are significantly high risk compared to the mean/medan

### step 2: Create variable for CRI calculation (corr_*) ####
#### step 2.1 make corr_* variable coded as positive significant categories - 1, others: 0 (USER COMMENT: sometimes there is an 0.5) ####
corr_submp_high_risk_groups <- c(10:99) # based on the regression outputs in step 1.3, indicating that e.g. X:X days or under is very unusually short.
corr_submp_medium_risk_groups <- c(1:5) # based on the regression outputs in step 1.3, indicating that e.g. X:X days or under is unusually short.

HR_data<-HR_data %>% 
  mutate(corr_submp_reg=ifelse(subm_p_quantiles %in% corr_submp_high_risk_groups, 1,
                               ifelse(subm_p_quantiles %in% corr_submp_medium_risk_groups, 0.5, 0))) %>% 
  mutate(corr_submp_reg=ifelse(subm_p_quantiles == '99', 9, corr_submp_reg)) %>% 
  mutate(corr_submp_reg=as.factor(corr_submp_reg))

#### step 2.2 keep missing corr_* as 9 - make 2 variables one with 9-s (corr_*) and one without 9-s (corr_*_cri) ####
HR_data<-HR_data %>% 
  mutate(corr_submp_cri=ifelse(subm_p_quantiles %in% corr_submp_high_risk_groups, 1,
                               ifelse(subm_p_quantiles %in% corr_submp_medium_risk_groups, 0.5, 0))) %>% 
  mutate(corr_submp_cri=ifelse(subm_p_quantiles == '99', NA, corr_submp_cri)) %>% 
  mutate(corr_submp_cri=as.factor(corr_submp_cri))

table(HR_data$corr_submp_cri, useNA = "ifany")

### step 3: Run validation regressions ####
# Fit logistic regression model
corr_submp_valid_reg <- glm(
  as.formula(paste("corr_singleb_cri ~ corr_submp_reg + ", previously_validated_indicators, controls)),
  data = HR_data, 
  family = binomial
)

# Get summary results
extract_reg_summary(corr_submp_valid_reg)

# Check percentage of data flagged
nrow(HR_data[HR_data$corr_submp_cri==1,])/nrow(HR_data) * 100
# 57.8% of the contracts - pretty high
# No risk: 33 - 39 days
# Medium risk: 0 - 32 days
# High risk: 40 - 365 days

# ##### extra step if needed: recoding missing as risky ####
# table(HR_data$corr_submp_reg, useNA = "ifany")
# table(HR_data$corr_submp_cri, useNA = "ifany")
# 
# HR_data <- HR_data %>%
#   mutate(corr_submp_reg = ifelse(corr_submp_reg == 9, 1, corr_submp_reg %>% as.character() %>% as.numeric) %>% as.factor()) %>% # USER COMMENT: Change 1 to 0.5 if missing is only medium risk
#   mutate(corr_submp_cri = ifelse(is.na(corr_submp_cri), 1, corr_submp_reg %>% as.character() %>% as.numeric) %>% as.factor())# USER COMMENT: Change 1 to 0.5 if missing is only medium risk
# 
# table(HR_data$corr_submp_reg, useNA = "ifany")
# table(HR_data$corr_submp_cri, useNA = "ifany")

### step 4: Add to the list of previously_validated_indicators ####
previously_validated_indicators <- "corr_proc_reg  + corr_submp_reg + "


##🟠 Decision period - corr_decp_reg ####
### step 0: Visualise decision period by corr_proc_reg ####
decp_proc_hist <- HR_data %>%
  #dplyr::filter(dec_p_days<=200) %>% # May add to catch more nuanced differences
  ggplot(aes(x = dec_p_days, fill = corr_proc_reg,  colour = corr_proc_reg)) +
  geom_histogram(alpha = 0.5, position = "identity") +
  scale_y_continuous(labels = scales::comma) +
  labs(x = "Decision period",
       y = "Number of contracts") +
  custom_theme +
  theme(
    #legend.title = element_blank(),
    #text = element_text(size = 30),
    axis.text.x = element_text(vjust = 1.1, hjust=1)
  )

# Check plot
decp_proc_hist

# Save plot
ggsave("figures/mid-validation_figures/06_HR_TED_decp_proc_hist.png", decp_proc_hist, width = 14, height = 10, dpi = 300)

### step 1: Run flagging regression ####
#### step 1.1 Iterating on quantiles used ####
HR_data <- HR_data %>%
  mutate(
    dec_p_quantiles=ifelse(!is.na(bidder_id ), ntile(dec_p_days, n=20), NA)
  )
# USER COMMENT: I used the same approach as described with submission period

HR_data <- HR_data %>% mutate(dec_p_quantiles=ifelse(is.na(dec_p_days),99,dec_p_quantiles))
HR_data$dec_p_quantiles <- factor(HR_data$dec_p_quantiles, ordered=FALSE)
table(HR_data$dec_p_quantiles, useNA = "ifany")

# Determining reference category
HR_data$dec_p_days %>% as.numeric() %>% median(na.rm = T) # 46 days
as.numeric(names(which.max(table(na.omit(HR_data$dec_p_days))))) #Mode: 21 days


# The median submission period is 46, and it falls in the 5th group (10 Deciles)

decp_reference <- 
  HR_data %>% 
  dplyr::filter(dec_p_quantiles != 99) %>% 
  group_by(dec_p_quantiles) %>% dplyr::summarize(n(), mean(dec_p_days,na.rm = TRUE), min(dec_p_days,na.rm = TRUE), max(dec_p_days,na.rm = TRUE))

# decp_reference %>% View()

# HR_data <- HR_data %>% mutate(dec_p_quantiles=relevel(dec_p_quantiles, ref = 4)) 
HR_data <- HR_data %>% mutate(dec_p_quantiles=relevel(dec_p_quantiles, ref = 6)) 

#### step 1.2 Run flagging regression ####
corr_decp_flagging_reg <- glm(
  as.formula(paste("corr_singleb_cri ~ dec_p_quantiles + ", previously_validated_indicators, controls)),
  data = HR_data, 
  family = binomial
)

# Based on the mode (10 deciles) - 4th group
# 1st group is high risk 0-58
# 2nd and 3rd are medium risk 59-71 

# Based on the mode (10 deciles) - 7th group
# 1st group is high risk - larger coef. 0-45
# 2nd is  medium risk 46-58

# The 20 deciles regression seems to be more accuracte

# Get summary results
extract_reg_summary(corr_decp_flagging_reg)
print(extract_reg_summary(corr_decp_flagging_reg)$main_coefficients, n = Inf)


### step 2: Create variable for CRI calculation (corr_*) ####
#### step 2.1 make corr_* variable coded as positive significant categories - 1, others: 0 (USER COMMENT: sometimes there is an 0.5) ####
corr_decp_high_risk_groups <- c(1) # based on the regression outputs in step 1.3, indicating that e.g. X:X days or under is very unusually short.
corr_decp_medium_risk_groups <- c(2) # based on the regression outputs in step 1.3, indicating that e.g. X:X days is unusually short.

HR_data<-HR_data %>% 
  mutate(corr_decp_reg=ifelse(dec_p_quantiles %in% corr_decp_high_risk_groups, 1,
                              ifelse(dec_p_quantiles %in% corr_decp_medium_risk_groups, 0.5, 0))) %>% 
  mutate(corr_decp_reg=ifelse(dec_p_quantiles == '99', 9, corr_decp_reg)) %>% 
  mutate(corr_decp_reg=as.factor(corr_decp_reg))

table(HR_data$corr_decp_reg)

#### step 2.2 keep missing corr_* as 9 - make 2 variables one with 9-s (corr_*) and one without 9-s (corr_*_cri) ####
HR_data<-HR_data %>% 
  mutate(corr_decp_cri=ifelse(dec_p_quantiles %in% corr_decp_high_risk_groups, 1,
                              ifelse(dec_p_quantiles %in% corr_decp_medium_risk_groups, 0.5, 0))) %>% 
  mutate(corr_decp_cri=ifelse(dec_p_quantiles == '99', NA, corr_decp_cri)) %>% 
  mutate(corr_decp_cri=as.factor(corr_decp_cri))

table(HR_data$corr_decp_cri, useNA = "ifany")

### step 3: Run validation regressions ####
# Fit logistic regression model
corr_decp_valid_reg <- glm(
  as.formula(paste("corr_singleb_cri ~ corr_decp_reg + ", previously_validated_indicators, controls)),
  data = HR_data, 
  family = binomial
)

# Get summary results
extract_reg_summary(corr_decp_valid_reg)
# Valid

# Check percentage of data flagged
table(HR_data$corr_decp_cri, useNA = "always")
nrow(HR_data[HR_data$corr_decp_cri==0.5 | HR_data$corr_decp_cri==1,])/nrow(HR_data) * 100
# 17.8% of the contracts - ok
# No risk: 58 - 713 days
# Medium risk: 46 - 58 days 
# High risk: 0 - 45 days


# ##### extra step if needed: recoding missing as risky ####
# table(HR_data$corr_decp_reg, useNA = "ifany")
# table(HR_data$corr_decp_cri, useNA = "ifany")
# 
# HR_data <- HR_data %>%
#   mutate(corr_decp_reg = ifelse(corr_decp_reg == 9, 0.5, corr_decp_reg %>% as.character() %>% as.numeric) %>% as.factor()) %>% # USER COMMENT: Change 1 to 0.5 if missing is only medium risk
#   mutate(corr_decp_cri = ifelse(is.na(corr_decp_cri), 0.5, corr_decp_reg %>% as.character() %>% as.numeric) %>% as.factor())# USER COMMENT: Change 1 to 0.5 if missing is only medium risk
# 
# table(HR_data$corr_decp_reg, useNA = "ifany")
# table(HR_data$corr_decp_cri, useNA = "ifany")

### step 4: Add corr_decp_reg to the list of previously_validated_indicators ####
previously_validated_indicators <- "corr_proc_reg + corr_submp_reg + corr_decp_reg + "

##🟠 Bidder Share - corr_bidder_share ####

### Contract-level Regression #####

HR_data <- HR_data %>%
  mutate(across(starts_with("tender_indicator"),
                ~ ifelse(is.na(.x), NA_real_, .x / 100)))

corr_buyer_conc_valid_reg_cont <- glm(
  as.formula(paste("tender_indicator_INTEGRITY_SINGLE_BID ~ corr_bidder_share + ", previously_validated_indicators, controls)),
  data = HR_data, 
  family = binomial
)
extract_reg_summary(corr_buyer_conc_valid_reg_cont)

corr_buyer_conc_valid_reg_cont_filt <- glm(
  as.formula(paste("corr_singleb_cri ~ corr_bidder_share_filt + ", previously_validated_indicators, controls)),
  data = HR_data, 
  family = binomial
)
extract_reg_summary(corr_buyer_conc_valid_reg_cont_filt)
# Filtered version is valid on the contract level
# We validate it on the correct level of data aggregation 

### Buyer-Bidder-Year-level Regression #####

table(HR_data$corr_singleb_cri, useNA = "always")
table(HR_data$corr_proc_cri, useNA = "always")
table(HR_data$corr_submp_cri, useNA = "always")
table(HR_data$corr_decp_cri, useNA = "always")

table(is.na(HR_data$corr_bidder_share), useNA = "always")

# Create the total contract values needed for grouping the data
HR_data <- HR_data %>%
  group_by(buyer_id) %>%
  mutate(buyer_total_number_of_contracts = n(),
         buyer_total_contract_value = sum(bid_price, na.rm = T)) %>%
  ungroup()

HR_data <- HR_data %>%
  group_by(bidder_id) %>%
  mutate(bidder_total_number_of_contracts = n(),
         bidder_total_contract_value = sum(bid_price, na.rm = T)) %>%
  ungroup()

# Aggregate data to the buyer-bidder-year level 
HR_data <- HR_data %>%
  mutate(
    corr_singleb_cri = as.numeric(as.character(corr_singleb_cri)),
    corr_proc_cri    = as.numeric(as.character(corr_proc_cri)),
    corr_submp_cri   = as.numeric(as.character(corr_submp_cri)),
    corr_decp_cri    = as.numeric(as.character(corr_decp_cri))
  )


df_buyers_bidders <- HR_data  %>% group_by(buyer_id, bidder_id, tender_year) %>% 
  summarize(
    corr_singleb_cri = mean(corr_singleb_cri, na.rm = T),
    corr_proc_cri = mean(corr_proc_cri, na.rm = T),
    corr_submp_cri = mean(corr_submp_cri, na.rm = T),
    subm_p_days = mean(subm_p_days, na.rm = T),
    corr_decp_cri = mean(corr_decp_cri, na.rm = T),
    dec_p_days = mean(dec_p_days, na.rm = T),
    corr_bidder_share = first(corr_bidder_share, na.rm = T),
    corr_bidder_share_filt = first(corr_bidder_share_filt, na.rm = T),
    buyer_yearly_number_of_contracts = first(buyer_yearly_number_of_contracts, na.rm = T),
    bidder_yearly_number_of_contracts = first(bidder_yearly_number_of_contracts, na.rm = T),
    buyer_total_number_of_contracts = first(buyer_total_number_of_contracts, na.rm = T),
    bidder_total_number_of_contracts = first(bidder_total_number_of_contracts, na.rm = T),
    buyer_total_contract_value = first(buyer_total_contract_value, na.rm = T),
    bidder_total_contract_value = first(bidder_total_contract_value, na.rm = T),
    contract_value_pair_total = sum(bid_price, na.rm= T),
    buyer_buyerType = first(buyer_buyerType, na.rm = T),
    buyer_nuts = first(buyer_nuts, na.rm = T)
  ) %>% 
  ungroup() %>% 
  filter(!is.na(buyer_id))

table(is.na(df_buyers_bidders$corr_proc_cri))
table(is.na(df_buyers_bidders$corr_submp_cri))
table(is.na(df_buyers_bidders$corr_decp_cri))

table(is.na(df_buyers_bidders$corr_bidder_share))
table(is.na(df_buyers_bidders$corr_bidder_share_filt))

#### Prepare controls for regression ####

# Pair contract value
df_buyers_bidders <- df_buyers_bidders %>%
  mutate(contract_value_pair_total = as.numeric(contract_value_pair_total)) %>%
  group_by(tender_year) %>%
  mutate(contract_value_pair_total10 = xtile(contract_value_pair_total, n = 10)) %>%
  ungroup()
df_buyers_bidders$contract_value_pair_total10 = tidyr::replace_na(df_buyers_bidders$contract_value_pair_total10, 99)
df_buyers_bidders$contract_value_pair_total10 <- as.factor(df_buyers_bidders$contract_value_pair_total10)
table(df_buyers_bidders$contract_value_pair_total10 )

# Buyer contract value
df_buyers_bidders <- df_buyers_bidders %>%
  mutate(buyer_total_contract_value = as.numeric(buyer_total_contract_value)) %>%
  # group_by(tender_year) %>%
  mutate(buyer_total_contract_value10 = xtile(buyer_total_contract_value, n = 10)) %>% # USER COMMENT: change bid_price to your proper variable name if needed
  ungroup()
df_buyers_bidders$buyer_total_contract_value10 = tidyr::replace_na(df_buyers_bidders$buyer_total_contract_value10, 99)
df_buyers_bidders$buyer_total_contract_value10 <- as.factor(df_buyers_bidders$buyer_total_contract_value10)
table(df_buyers_bidders$buyer_total_contract_value10 )

# Bidder contract value
df_buyers_bidders <- df_buyers_bidders %>%
  mutate(bidder_total_contract_value = as.numeric(bidder_total_contract_value)) %>%
  # group_by(tender_year) %>%
  mutate(bidder_total_contract_value10 = xtile(bidder_total_contract_value, n = 10)) %>% # USER COMMENT: change bid_price to your proper variable name if needed
  ungroup()
df_buyers_bidders$bidder_total_contract_value10 = tidyr::replace_na(df_buyers_bidders$bidder_total_contract_value10, 99)
df_buyers_bidders$bidder_total_contract_value10 <- as.factor(df_buyers_bidders$bidder_total_contract_value10)
table(df_buyers_bidders$bidder_total_contract_value10 )

# Buyer total number of contracts
df_buyers_bidders <- df_buyers_bidders %>%
  mutate(buyer_total_number_of_contracts = as.numeric(buyer_total_number_of_contracts)) %>%
  # group_by(tender_year) %>%
  mutate(buyer_total_number_of_contracts10 = xtile(buyer_total_number_of_contracts, n = 10)) %>% # USER COMMENT: change bid_price to your proper variable name if needed
  ungroup()
df_buyers_bidders$buyer_total_number_of_contracts10 = tidyr::replace_na(df_buyers_bidders$buyer_total_number_of_contracts10, 99)
df_buyers_bidders$buyer_total_number_of_contracts10 <- as.factor(df_buyers_bidders$buyer_total_number_of_contracts10)
table(df_buyers_bidders$buyer_total_number_of_contracts10 )

# Bidder total number of contracts
df_buyers_bidders <- df_buyers_bidders %>%
  mutate(bidder_total_number_of_contracts = as.numeric(bidder_total_number_of_contracts)) %>%
  # group_by(tender_year) %>%
  mutate(bidder_total_number_of_contracts10 = xtile(bidder_total_number_of_contracts, n = 10)) %>% # USER COMMENT: change bid_price to your proper variable name if needed
  ungroup()
df_buyers_bidders$bidder_total_number_of_contracts10 = tidyr::replace_na(df_buyers_bidders$bidder_total_number_of_contracts10, 99)
df_buyers_bidders$bidder_total_number_of_contracts10 <- as.factor(df_buyers_bidders$bidder_total_number_of_contracts10)
table(df_buyers_bidders$bidder_total_number_of_contracts10 )

# Buyer yearly number of contracts
df_buyers_bidders <- df_buyers_bidders %>%
  mutate(buyer_yearly_number_of_contracts = as.numeric(buyer_yearly_number_of_contracts)) %>%
  group_by(tender_year) %>%
  mutate(buyer_yearly_number_of_contracts10 = xtile(buyer_yearly_number_of_contracts, n = 10)) %>% # USER COMMENT: change bid_price to your proper variable name if needed
  ungroup()
df_buyers_bidders$buyer_yearly_number_of_contracts10 = tidyr::replace_na(df_buyers_bidders$buyer_yearly_number_of_contracts10, 99)
df_buyers_bidders$buyer_yearly_number_of_contracts10 <- as.factor(df_buyers_bidders$buyer_yearly_number_of_contracts10)
table(df_buyers_bidders$buyer_yearly_number_of_contracts10 )

# Bidder yearly number of contracts
df_buyers_bidders <- df_buyers_bidders %>%
  mutate(bidder_yearly_number_of_contracts = as.numeric(bidder_yearly_number_of_contracts)) %>%
  group_by(tender_year) %>%
  mutate(bidder_yearly_number_of_contracts10 = xtile(bidder_yearly_number_of_contracts, n = 10)) %>% # USER COMMENT: change bid_price to your proper variable name if needed
  ungroup()
df_buyers_bidders$bidder_yearly_number_of_contracts10 = tidyr::replace_na(df_buyers_bidders$bidder_yearly_number_of_contracts10, 99)
df_buyers_bidders$bidder_yearly_number_of_contracts10 <- as.factor(df_buyers_bidders$bidder_yearly_number_of_contracts10)
table(df_buyers_bidders$bidder_yearly_number_of_contracts10 )

# Buyer location 
first_two <- substr(HR_data$buyer_nuts, 1, 2)
country_code <- names(sort(table(first_two), decreasing = TRUE))[1]
country_code
df_buyers_bidders <- df_buyers_bidders %>% 
  mutate(
    buyer_nuts_control = ifelse(!startsWith(buyer_nuts, country_code), "EXT", buyer_nuts)
  )
df_buyers_bidders$buyer_nuts_control %>% table(useNA = "ifany")
df_buyers_bidders <- df_buyers_bidders %>%
  mutate(buyer_nuts2_control = substr(buyer_nuts_control, 1, 4))

# Coding missing values as "99"
df_buyers_bidders$buyer_nuts2_control = tidyr::replace_na(df_buyers_bidders$buyer_nuts2_control, "99")
is.factor(df_buyers_bidders$buyer_nuts2_control)
df_buyers_bidders$buyer_nuts2_control <- as.factor(df_buyers_bidders$buyer_nuts2_control)
df_buyers_bidders$buyer_nuts2_control %>% table(useNA = "ifany")
df_buyers_bidders$buyer_nuts2_control %>% is.na() %>% sum() # 0
is.factor(df_buyers_bidders$buyer_nuts2_control) # TRUE

# Buyer Type
# Recode missing as 99
df_buyers_bidders$buyer_type <- ifelse(is.na(df_buyers_bidders$buyer_buyerType), 99, df_buyers_bidders$buyer_buyerType)
df_buyers_bidders$buyer_type_control <- ifelse(is.na(df_buyers_bidders$buyer_type) | df_buyers_bidders$buyer_type == "", 99, df_buyers_bidders$buyer_type)
df_buyers_bidders$buyer_type_control <- as.factor(df_buyers_bidders$buyer_type_control)
df_buyers_bidders$buyer_type_control %>% table(useNA = "ifany")
df_buyers_bidders$buyer_type_control %>% is.na() %>% sum() # 0
is.factor(df_buyers_bidders$buyer_type_control) # TRUE

# Ensure NAs are formatted correcly as we use stats from different packages
df_check <- filter(df_buyers_bidders, buyer_yearly_number_of_contracts >= 0)

# Check each variable for bad values
sapply(df_check[, c("corr_singleb_cri",
                    "corr_bidder_share")],
       function(x) sum(is.na(x) | is.nan(x) | is.infinite(x)))

df_buyers_bidders <- df_buyers_bidders %>%
  mutate(across(c(corr_singleb_cri, corr_bidder_share), 
                ~ replace(., is.infinite(.) | is.nan(.), NA)))

# Replacing missing risk indicators with average value
df_buyers_bidders <- df_buyers_bidders %>% 
  mutate(
    corr_proc_cri_miss = ifelse(is.na(corr_proc_cri),mean(corr_proc_cri, na.rm = TRUE),corr_proc_cri),
    corr_submp_cri_miss = ifelse(is.na(corr_submp_cri),mean(corr_submp_cri, na.rm = TRUE),corr_submp_cri),
    corr_decp_cri_miss = ifelse(is.na(corr_decp_cri),mean(corr_decp_cri, na.rm = TRUE),corr_decp_cri))

# table(df_buyers_bidders$corr_bidder_share)
is.numeric(df_buyers_bidders$corr_bidder_share)
is.factor(df_buyers_bidders$tender_year)

# table(df_buyers_bidders$buyer_nuts2_control)
# table(df_buyers_bidders$buyer_type_control)
# table(df_buyers_bidders$tender_year)

# Regressions
buyer_conc_validation <- lm(corr_singleb_cri ~ 
                              corr_bidder_share +
                              # Indicators 
                              corr_proc_cri_miss +
                              corr_submp_cri_miss +
                              corr_decp_cri_miss +
                              # Controls
                              contract_value_pair_total10 +
                              buyer_total_contract_value10 +
                              bidder_total_contract_value10 +
                              buyer_nuts2_control +
                              buyer_type_control +
                              tender_year ,
                            # factor(buyer_id) +
                            data = filter(df_buyers_bidders, buyer_yearly_number_of_contracts>=0)) 
extract_reg_summary(buyer_conc_validation)

table(is.na(df_buyers_bidders$corr_bidder_share_filt))
table(df_buyers_bidders[!is.na(df_buyers_bidders$corr_bidder_share_filt),]$buyer_total_number_of_contracts)

buyer_conc_validation_filt <- lm(corr_singleb_cri ~ 
                                   corr_bidder_share_filt +
                                   # Indicators 
                                   corr_proc_cri_miss +
                                   corr_submp_cri_miss +
                                   corr_decp_cri_miss +
                                   # Controls
                                   contract_value_pair_total10 +
                                   buyer_total_contract_value10 +
                                   bidder_total_contract_value10 +
                                   buyer_nuts2_control +
                                   buyer_type_control +
                                   # factor(buyer_id) +
                                   tender_year ,
                                 data = filter(df_buyers_bidders, buyer_yearly_number_of_contracts>=0)) 
extract_reg_summary(buyer_conc_validation_filt)
# Valid - we lose significance of the submission period risk here 

#### Try the categorical version of the indicator ####

df_buyers_bidders <- df_buyers_bidders %>%
  mutate(
    share_quantiles = ifelse(!is.na(buyer_id) & !is.na(bidder_id), ntile(corr_bidder_share_filt, n = 10), NA)
  )
df_buyers_bidders <- df_buyers_bidders %>% mutate(share_quantiles = ifelse(is.na(corr_bidder_share_filt), 99, share_quantiles))
df_buyers_bidders$share_quantiles <- factor(df_buyers_bidders$share_quantiles, ordered=FALSE)
table(df_buyers_bidders$share_quantiles)

# Determining reference category
df_buyers_bidders$corr_bidder_share_filt %>% as.numeric() %>% mean(na.rm = T) # 0.06616923
df_buyers_bidders$corr_bidder_share_filt %>% as.numeric() %>% median(na.rm = T) # 0.003889969
# Mode would always be too low - use median
as.numeric(names(which.max(table(na.omit(df_buyers_bidders$corr_bidder_share_filt))))) #0

reference <- df_buyers_bidders %>%
  dplyr::filter(share_quantiles != 99) %>%
  group_by(share_quantiles) %>% dplyr::summarize(n(), mean(corr_bidder_share_filt,na.rm = TRUE), min(corr_bidder_share_filt,na.rm = TRUE), max(corr_bidder_share_filt,na.rm = TRUE))

reference %>% View()

# Median is the 5th group - 10 deciles
df_buyers_bidders <- df_buyers_bidders %>% mutate(share_quantiles=relevel(share_quantiles, ref = 5))

buyer_conc_validation <- lm(corr_singleb_cri ~ 
                              share_quantiles +
                              # Indicators 
                              corr_proc_cri_miss +
                              corr_submp_cri_miss +
                              corr_decp_cri_miss +
                              # Controls
                              contract_value_pair_total10 +
                              buyer_total_contract_value10 +
                              bidder_total_contract_value10 +
                              buyer_nuts2_control +
                              buyer_type_control +
                              # factor(buyer_id) +
                              tender_year ,
                            data = filter(df_buyers_bidders, buyer_yearly_number_of_contracts>=0)) 
extract_reg_summary(buyer_conc_validation)

# Validation notes example
# Above the median is risky
# Group together as high risk for simplicity 

df_buyers_bidders <-df_buyers_bidders %>% 
  mutate(
    corr_bidder_share_filt_bi = ifelse(corr_bidder_share_filt>0.003889969, 1, 0),
    corr_bidder_share_filt_bi =ifelse(is.na(corr_bidder_share_filt),NA,corr_bidder_share_filt_bi)
  )
table(df_buyers_bidders$corr_bidder_share_filt_bi)

buyer_conc_validation <- lm(corr_singleb_cri ~ 
                              factor(corr_bidder_share_filt_bi) +
                              # Indicators 
                              corr_proc_cri_miss +
                              corr_submp_cri_miss +
                              corr_decp_cri_miss +
                              # Controls
                              contract_value_pair_total10 +
                              buyer_total_contract_value10 +
                              bidder_total_contract_value10 +
                              buyer_nuts2_control +
                              buyer_type_control +
                              # factor(buyer_id) +
                              tender_year ,
                            data = filter(df_buyers_bidders, buyer_yearly_number_of_contracts>=0)) 
extract_reg_summary(buyer_conc_validation)
# Valid

# transfer result to the working HR_data
table(df_buyers_bidders$corr_bidder_share_filt_bi, useNA = "always")
# 50% of the buyer-bidder-year level data

HR_data <-HR_data %>% 
  mutate(
    corr_bidder_share_filt_bi = ifelse(corr_bidder_share_filt>0.236956725, 1, 0),
    corr_bidder_share_filt_bi =ifelse(is.na(corr_bidder_share_filt),NA,corr_bidder_share_filt_bi)
  )


HR_data <-HR_data %>% 
  mutate(
    corr_bidder_share_filt_bi_reg = ifelse(is.na(corr_bidder_share_filt_bi), 9, corr_bidder_share_filt_bi),
    corr_bidder_share_filt_bi_reg = factor(corr_bidder_share_filt_bi_reg)
  )
table(HR_data$corr_bidder_share_filt_bi_reg, useNA = "always")
table(HR_data$corr_bidder_share_filt_bi, useNA = "always")
# 9.8% of the contract level data - flagged as risky 


# VII. CRI generation ####
## CRI validation ####

# All indicators together - contract level

whole_cri_valid_reg <- glm(
  corr_singleb_cri ~ 
    corr_proc_reg + corr_submp_reg + corr_decp_reg  + corr_bidder_share_filt_bi_reg +
    ca_contract_value10 + buyer_type_control + tender_supplyType_control + tender_year + marketid, 
  data = HR_data, 
  family = binomial
)

#Get summary results
extract_reg_summary(whole_cri_valid_reg)

## CRI calculation ####
# Creating a list of CRI indicators
risk_indicators_cri = c( # USER COMMENT: keep only valid indicators here
  'corr_singleb_cri',
  'corr_proc_cri',
  'corr_submp_cri',
  'corr_decp_cri',
  'corr_bidder_share_filt_bi'
)

# changing to numeric type to sum up CRI
HR_data <- HR_data %>% mutate_at(risk_indicators_cri, funs(as.numeric(as.character(.)))) # changing to numeric type to sum up CRI

# Some checks on CRI individual indicators
HR_data[,risk_indicators_cri] %>% lapply(function(x) typeof(x)) 
HR_data[,risk_indicators_cri] %>% lapply(function(x) unique(x))

# Calculating CRI 
f_mean <- function(x) mean(x[!is.na(x) & x!=9]) # function to get average of risk indicators without missing values 
HR_data <- as.data.frame(HR_data) # HR_data set was imported as HR_data table initially
HR_data$CRI <- HR_data[,risk_indicators_cri] %>% apply(1, f_mean)

# CRI checks
sum(!is.na(HR_data$CRI))
range(HR_data$CRI, na.rm=TRUE)
HR_data %>% select(c(tender_id, all_of(risk_indicators_cri), CRI)) %>% sample_n(5)
ggplot(HR_data, aes(x=CRI))+geom_histogram(na.rm = TRUE)+theme_bw() 


# VIII. Post-validation figures ####
## CRI histograms ####

### Contracts Latvia ####
postCRI_fig_1_1_hist_CRI_contracts <- HR_data %>%
  ggplot(aes(x = CRI)) +
  geom_histogram(fill = "#146244", color = "black") +
  scale_y_continuous(labels = scales::comma) +
  custom_theme +
  coord_cartesian(xlim = c(0, 1)) +
  labs(
    title = "Distribution of Corruption Risk Index scores\nAll contracts",
    x     = "CRI scores",
    y     = "Number of contracts"
  )

postCRI_fig_1_1_hist_CRI_contracts  

ggsave("figures/post-validation_figures/01A_HR_TED_hist_CRI_contracts.png", plot = postCRI_fig_1_1_hist_CRI_contracts,  device = "png",
       scale = 2, width = 14, height = 9, units = c("cm"),
       dpi = 300, limitsize = TRUE, bg = "white")

### Contracts EDZL ####
postCRI_fig_1_1_hist_CRI_contracts_edzl <- HR_data %>% filter(company_flag ==1) %>%
  ggplot(aes(x = CRI)) +
  geom_histogram(fill = "#146244", color = "black") +
  scale_y_continuous(labels = scales::comma) +
  custom_theme +
  coord_cartesian(xlim = c(0, 1)) +
  labs(
    title = "Distribution of Corruption Risk Index scores\nEDZL",
    x     = "CRI scores",
    y     = "Number of contracts"
  )

postCRI_fig_1_1_hist_CRI_contracts_edzl

ggsave("figures/post-validation_figures/01A_HR_TED_hist_CRI_contracts.png", plot = postCRI_fig_1_1_hist_CRI_contracts_edzl,  device = "png",
       scale = 2, width = 14, height = 9, units = c("cm"),
       dpi = 300, limitsize = TRUE, bg = "white")

### Suppliers ####

## we have 5 redflags, 1 redflag 1 / 5 which is around 20%, so any company on 165 will have on average 1 redflag for each 10 contracts 

# Averages by Bidders - more than 10 contracts
CRI_supplier_data <- HR_data %>% 
  dplyr::filter(!is.na(bidder_id)) %>% 
  group_by(bidder_id) %>%
  dplyr::summarize(
    n= n(),
    mean_CRI = mean(CRI, na.rm=TRUE)
  ) %>%
  dplyr::filter(n>10)

postCRI_fig_1_2_hist_CRI_suppliers <- CRI_supplier_data %>%
  ggplot(aes(x = mean_CRI)) +
  geom_histogram(fill = "#146244", color = "black") +
  scale_y_continuous(labels = scales::comma) +
  coord_cartesian(xlim = c(0, 1)) +
  custom_theme +
  labs(
    title = "Distribution of Corruption Risk Index scoress\nSuppliers with more than 10 contracts",
    x     = "CRI scores",
    y     = "Number of suppliers"
  )

postCRI_fig_1_2_hist_CRI_suppliers

# Averages by Bidders - more than 10 contracts
CRI_supplier_data_edzl <- HR_data %>% filter(company_flag ==1) %>%
  dplyr::filter(!is.na(bidder_id)) %>% 
  group_by(bidder_id) %>%
  dplyr::summarize(
    n= n(),
    mean_CRI = mean(CRI, na.rm=TRUE)
  ) %>%
  dplyr::filter(n>10)

postCRI_fig_1_2_hist_CRI_suppliers_edzl <- CRI_supplier_data_edzl %>%
  ggplot(aes(x = mean_CRI)) +
  geom_histogram(fill = "#146244", color = "black") +
  scale_y_continuous(labels = scales::comma) +
  coord_cartesian(xlim = c(0, 1)) +
  custom_theme +
  labs(
    title = "Distribution of Corruption Risk Index scoress\nSuppliers with more than 10 contracts",
    x     = "CRI scores",
    y     = "Number of suppliers"
  )

postCRI_fig_1_2_hist_CRI_suppliers_edzl

### Specific suppliers Topographic services

# Filter for specific companies (example names)
filtered_companies <- HR_data %>%
  filter(str_detect(bidder_name, regex("latvijasmerniekslv|metrum sia|sia metrum|swietelsky", ignore_case = TRUE)))

# Summarize by bidder_id
filtered_summary <- filtered_companies %>%
  group_by(bidder_name) %>%
  summarize(
    n = n(),
    mean_CRI = mean(CRI, na.rm = TRUE)
  )

# Plot
ggplot(filtered_summary, aes(x = reorder(bidder_name, mean_CRI), y = mean_CRI)) +
  geom_col(fill = "#146244") +
  coord_flip() +
  labs(
    title = "Mean CRI for Selected Suppliers",
    x = "Supplier",
    y = "Mean CRI"
  ) +
  theme_minimal()


ggsave("figures/post-validation_figures/01B_HR_TED_hist_CRI_suppliers.png", plot = postCRI_fig_1_2_hist_CRI_suppliers,  device = "png",
       scale = 2, width = 14, height = 9, units = c("cm"),
       dpi = 300, limitsize = TRUE, bg = "white")




## CRI and indicators over time ####
# Prepare the data for plotting
indicators <- c(
  "CRI", "corr_singleb_cri", "corr_bidder_share_filt_bi", "corr_proc_cri", 
  "corr_submp_cri", "corr_decp_cri"
)

HR_data_long <- HR_data %>%
  select(tender_year, all_of(indicators)) %>%
  pivot_longer(cols = all_of(indicators), names_to = "indicator", values_to = "value") %>%
  group_by(tender_year, indicator) %>%
  dplyr::summarize(mean_value = mean(value, na.rm = TRUE), .groups = "drop")

HR_data_long <- HR_data_long %>%
  mutate(tender_year = as.numeric(as.character(tender_year)))

# Define the color palette for the lines
line_colors <- c(
  CRI = "#146244", corr_singleb_cri = "#1CAD82", corr_bidder_share_filt_bi = "#1CAD82", 
  corr_proc_cri = "#1CAD82", corr_nocft_cri = "#1CAD82", corr_submp_cri = "#1CAD82", 
  corr_decp_cri = "#1CAD82"
)

# Define custom facet labels
facet_labels <- c(
  CRI = "Corruption Risk Index",
  corr_singleb_cri = "Single bidding",
  corr_bidder_share_filt_bi = "Bidder share",
  corr_proc_cri = "Procedure type",
  corr_submp_cri = "Submission period",
  corr_decp_cri = "Decision period"
)

# Create the line chart
postCRI_fig_2_CRI_indicators_by_year <- HR_data_long %>% 
  ggplot(aes(x = tender_year, y = mean_value, color = indicator)) +
  geom_line(size = 1) +
  scale_color_manual(values = line_colors) +
  facet_wrap(~ indicator, scales = "fixed", labeller = as_labeller(facet_labels)) +  # Custom facet titles
  coord_cartesian(ylim = c(0, 1)) +
  labs(
    title = "Trends in Corruption Risk Indicators (CRI and Others) by Year",
    x = "Year",
    y = "Mean Value"
  ) +
  custom_theme +
  theme(
    legend.position = "none",
    panel.grid = element_blank(),  # Remove grid lines
    plot.title = element_text(size = 18, hjust = 0.5, face = "bold"),  # Title size and centering
    axis.title.x = element_text(size = 18),  # X-axis title size
    axis.title.y = element_text(size = 18),  # Y-axis title size
    axis.text = element_text(size = 18),  # Axis text size
    strip.text = element_text(size = 18)  # Facet title size
  )

postCRI_fig_2_CRI_indicators_by_year

ggsave("figures/post-validation_figures/02_HR_TED_CRI_indicators_by_year.png", plot = postCRI_fig_2_CRI_indicators_by_year,
       device = "png", scale = 1, width = 30, height = 30, units = "cm",
       dpi = 600, limitsize = TRUE, bg = "white")

## Stacked CRI components ####
# CRI Stacked figure
risk_indicators_cri

# Set color palette 
component_colors <- c(
  "corr_singleb_cri" = alpha("red", 0.6),
  "corr_proc_cri" = alpha("blue", 0.6),
  "corr_submp_cri" = alpha("skyblue", 0.6),
  "corr_decp_cri" = alpha("darkolivegreen", 0.6),
  "corr_bidder_share_filt_bi" = alpha("gold", 0.6)
)

# Component labels
component_labels <- c(
  corr_singleb_cri = "Single Bidding",
  corr_proc_cri = "Procedure Type",
  corr_submp_cri = "Submission Period",
  corr_decp_cri = "Decision Period",
  corr_bidder_share_filt_bi = "Spending Concentration"
  
)

# Build pivot data
HR_data_cri_comp <- HR_data %>%
  select(all_of(risk_indicators_cri), CRI) %>%
  mutate(non_miss = rowSums(!is.na(across(starts_with("corr_"))))) %>%
  mutate(across(starts_with("corr_"), ~ ifelse(is.na(.x / non_miss), 1e-10, .x / non_miss))) %>%
  select(starts_with("corr_")) %>%
  pivot_longer(
    cols = everything(),
    names_to = "component",
    values_to = "value"
  ) %>%
  group_by(component) %>%
  summarise(mean_value = mean(value, na.rm = TRUE)) %>%
  ungroup() %>%
  arrange(desc(mean_value)) %>%
  mutate(
    cumulative = cumsum(mean_value),
    label = paste0(round(mean_value * 100, 1), "%"),
    label_position = cumulative - mean_value / 2
  )

# Plot Stacked bar chart single bar showing breakdown of CRI components
cri_comp_stacked_plot <- ggplot(HR_data_cri_comp, aes(x = "", y = mean_value, fill = component)) +
  geom_bar(stat = "identity", width = 0.5) +
  # geom_text(aes(y = cumulative, label = label), color = "black", size = 3) +
  scale_fill_manual(values = component_colors, labels = component_labels) +
  scale_y_continuous(breaks = seq(0, 0.5, by = 0.05)) + 
  coord_flip() +
  labs(
    title = "Contribution of CRI Components",
    x = NULL,
    y = "CRI Component Share",
    fill = "CRI Component"
  ) +
  theme_minimal() +
  theme(
    axis.text.y = element_blank(),
    axis.ticks.y = element_blank()
  ) +
  custom_theme +
  theme(
    legend.text = element_text(size = 8),
    legend.title = element_text(size = 9, face = "bold"),
    legend.key.size = unit(0.3, "cm"),
    plot.title = element_text(hjust = 0.5, face = "bold")
  )

cri_comp_stacked_plot


## Only Latvian Company
# Plot Stacked bar chart single bar showing breakdown of CRI components

HR_data_cri_comp <- HR_data %>%
  filter(company_flag == 1) %>%                                # <-- filter here
  select(all_of(risk_indicators_cri), CRI) %>%
  # Count how many corr_ components are non-missing per row
  mutate(non_miss = rowSums(!is.na(across(starts_with("corr_"))))) %>%
  # Avoid divide-by-zero: if non_miss==0 set denominator to 1 to avoid Inf/NaN
  mutate(non_miss = ifelse(non_miss == 0, 1, non_miss)) %>%
  # Normalize each corr_ component by number of non-missing components
  mutate(across(
    starts_with("corr_"),
    ~ {
      x <- .x / non_miss
      ifelse(is.na(x) | is.infinite(x), 0, x)                  # put missing to 0 for averaging
    }
  )) %>%
  select(starts_with("corr_")) %>%
  pivot_longer(
    cols = everything(),
    names_to = "component",
    values_to = "value"
  ) %>%
  group_by(component) %>%
  summarise(mean_value = mean(value, na.rm = TRUE), .groups = "drop") %>%
  arrange(desc(mean_value)) %>%
  mutate(
    cumulative      = cumsum(mean_value),
    label           = paste0(round(mean_value * 100, 1), "%"),
    label_position  = cumulative - mean_value / 2
  )

# 2) Plot (DO NOT filter in the plotting stage again)
cri_comp_stacked_plot <- ggplot(HR_data_cri_comp, aes(x = "", y = mean_value, fill = component)) +
  geom_bar(stat = "identity", width = 0.5) +
  scale_fill_manual(values = component_colors, labels = component_labels) +
  scale_y_continuous(breaks = seq(0, 0.5, by = 0.05)) +
  coord_flip() +
  labs(
    title = "Contribution of CRI Components Latvian Company",
    x = NULL,
    y = "CRI Component Share",
    fill = "CRI Component"
  ) +
  theme_minimal() +
  theme(
    axis.text.y  = element_blank(),
    axis.ticks.y = element_blank()
  ) +
  custom_theme +
  theme(
    legend.text     = element_text(size = 8),
    legend.title    = element_text(size = 9, face = "bold"),
    legend.key.size = unit(0.3, "cm"),
    plot.title      = element_text(hjust = 0.5, face = "bold")
  )

cri_comp_stacked_plot


rm(HR_data_cri_comp)

ggsave("figures/post-validation_figures/03A_HR_TED_CRI_indicators_stacked.png", plot = cri_comp_stacked_plot,  device = "png",
       scale = 2, width = 16, height = 9, units = c("cm"),
       dpi = 300, limitsize = TRUE, bg = "white")

# 1. Normalize contributions exactly as before
HR_data_cri_comp_norm <- HR_data %>%
  dplyr::select(all_of(risk_indicators_cri), CRI, company_flag) %>%
  dplyr::mutate(non_miss = rowSums(!is.na(across(starts_with("corr_"))))) %>%
  dplyr::mutate(across(
    starts_with("corr_"),
    ~ ifelse(is.na(.x / non_miss), 1e-10, .x / non_miss)
  ))

# --- FUNCTION to compute component contribution ---
compute_contrib <- function(df, group_name) {
  df %>%
    dplyr::select(starts_with("corr_")) %>%
    pivot_longer(cols = everything(), names_to = "component", values_to = "value") %>%
    group_by(component) %>%
    summarise(total_value = sum(value, na.rm = TRUE)) %>%
    ungroup() %>%
    mutate(
      total_percent = total_value / sum(total_value),
      label = paste0(round(total_percent * 100, 1), "%"),
      group = group_name
    )
}

# 2. Contributions for ALL data
component_all <- compute_contrib(HR_data_cri_comp_norm, "All data")

# 3. Contributions for COMPANY (company_flag == 1)
component_company <- compute_contrib(
  HR_data_cri_comp_norm %>% filter(company_flag == 1),
  "Company (EDZL)"
)

# 4. Merge into one dataset for plotting
component_contrib_both <- bind_rows(component_all, component_company)

cri_component_total_plot <- ggplot(
  component_contrib_both,
  aes(x = reorder(component, total_percent), y = total_percent, fill = group)
) +
  geom_col(position = position_dodge(width = 0.7), width = 0.6) +
  geom_text(
    aes(label = label),
    hjust = -0.1,
    size = 3,
    position = position_dodge(width = 0.7)
  ) +
  scale_y_continuous(
    labels = scales::percent_format(accuracy = 1),
    limits = c(0, max(component_contrib_both$total_percent) + 0.05)
  ) +
  scale_x_discrete(labels = component_labels) +
  scale_fill_manual(values = c(
    "All data" = alpha("#1CAD82", 0.7),
    "Company (EDZL)" = alpha("#005B9A", 0.7)   # soft blue for contrast
  )) +
  coord_flip() +
  labs(
    title = "Share of Each Component in Total CRI\nComparison: All Data vs. EDZL",
    x = NULL,
    y = "Share of Total CRI",
    fill = "Group"
  ) +
  theme_minimal() +
  custom_theme +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold")
  )

cri_component_total_plot

company_cri_data <- HR_data %>% filter(company_flag == 1)

# Density plot
ggplot() +
  geom_density(data = HR_data, aes(x = CRI, y = ..density..), fill = "grey70", alpha = 0.5) +
  geom_density(data = company_cri_data, aes(x = CRI, y = ..density..), fill = "#146244", alpha = 0.8) +
  scale_x_continuous(limits = c(0, 1)) +
  labs(
    title = "CRI Distribution: Latvian Implementing Company vs All Contracts",
    x = "CRI scores",
    y = "Density"
  ) +
  theme_bw()
