# GTI Utility Functions

# Install All required packages
# Install remotes if not already installed
# if (!requireNamespace("remotes", quietly = TRUE)) {
#   install.packages("remotes")
# }

# List of required packages and your current installed versions
packages_versions <- list(
  readr = "2.1.4",
  sandwich = "3.1.0",
  lmtest = "0.9.40",
  data.table = "1.14.8",
  haven = "2.5.2",
  ggplot2 = "3.4.2",
  huxtable = "5.5.6",
  estimatr = "1.0.6",
  naniar = "1.1.0",
  statar = "0.7.5",
  foreign = "0.8.84",
  benford.analysis = "0.1.5",
  stringr = "1.5.0",
  gridExtra = "2.3",
  patchwork = "1.1.2",
  cowplot = "1.1.1",
  # scales = "1.2.1",
  scales = "1.4.0",
  broom = "1.0.4",
  tidyverse = "2.0.0",
  glue = "1.6.2"
)

# Function to check and install exact version 
# for (pkg in names(packages_versions)) {
#   required_version <- packages_versions[[pkg]]
#   is_installed <- pkg %in% rownames(installed.packages())
#   version_ok <- is_installed && packageVersion(pkg) == required_version
# 
#   if (!version_ok) {
#     message(paste("Installing", pkg, "version", required_version))
#     remotes::install_version(pkg, version = required_version, dependencies = TRUE)
#   } else {
#     message(paste(pkg, "version", required_version, "is already installed"))
#   }
# }
# 
# # Load packages
# invisible(lapply(names(packages_versions), library, character.only = TRUE))

get_stars <- function(pval) {
  case_when(
    pval < 0.001 ~ "***",
    pval < 0.01  ~ "**",
    pval < 0.05  ~ "*",
    pval < 0.1   ~ ".",
    TRUE         ~ ""
  )
}

# Extract Regression Summary
extract_reg_summary <- function(model) {
  coef_main <- tidy(model) %>%
    filter(str_detect(term, "corr_|proc|cft_is_missing|subm_p|dec_p|dist|benford|CRI|MAD|share_quantiles|num_unique_markets_per_bidder")) %>%
    mutate(stars = get_stars(p.value))
  
  # model_stats <- glance(model) %>%
  #   select(nobs, AIC, BIC, logLik,r.squared, adj.r.squared)
  # Define which stats you'd like, but keep only those that exist
  desired_stats <- c("nobs", "AIC", "BIC", "logLik", "r.squared", "adj.r.squared")
  model_stats <- glance(model) %>%
    dplyr::select(any_of(desired_stats))  # <- avoids errors if columns are missing
  
  
  list(
    main_coefficients = coef_main,
    model_summary = model_stats
  )
}

# Check ids 
check_id_quality_df <- function(df_raw, iso = NA_character_) {
  
  id_types <- c("bidder_id", "buyer_id")
  
  results <- lapply(id_types, function(id_type) {
    id_vec <- df_raw[[id_type]]
    
    # missing %
    missing_pct <- mean(is.na(id_vec))*100
    
    # lengths
    lengths <- id_vec %>% na.omit() %>% as.character() %>% str_length()
    length_variation <- n_distinct(lengths)
    
    if (length(lengths) > 0) {
      length_counts <- table(lengths)
      most_common_length <- as.numeric(names(sort(length_counts, decreasing = TRUE)[1]))
      most_common_count <- as.numeric(sort(length_counts, decreasing = TRUE)[1])
      most_common_pct <- most_common_count / length(lengths) * 100
      
      # Count digits in most common length IDs
      most_common_ids <- id_vec %>% 
        na.omit() %>% 
        as.character() %>% 
        .[str_length(.) == most_common_length]
      
      # digits_in_most_common <- mode(str_count(most_common_ids, "\\d"))
      digit_counts <- str_count(most_common_ids, "\\d")
      
      if (length(digit_counts) > 0) {
        # find the most common digit count (mode)
        digits_in_most_common <- as.numeric(names(sort(table(digit_counts), decreasing = TRUE)[1]))
      } else {
        digits_in_most_common <- NA
      }
      
    } else {
      most_common_length <- NA
      most_common_count <- 0
      most_common_pct <- 0
      digits_in_most_common <- 0
    }
    
    
    # Per year availbility 
    per_year_coverage <- df_raw %>%
      group_by(tender_year) %>%
      summarise(
        n_obs = n(),
        coverage = mean(!is.na(.data[[id_type]])),
        .groups = "drop"
      ) %>%
      mutate(share_of_data = (n_obs / nrow(df_raw))*100)
    per_year_coverage_valid <-  per_year_coverage %>% 
      filter(share_of_data >= 5)
    years_present <- unique(per_year_coverage_valid$tender_year)
    years_with_id <- df_raw %>% filter(tender_year %in% years_present)%>% filter(!is.na(.data[[id_type]])) %>% pull(tender_year) %>% unique()
    
    
    # condition: only for years with >= 5% of total data
    per_year_condition <- all(per_year_coverage %>%
                                filter(share_of_data >= 5) %>%
                                pull(coverage) >= 0.60)
    
    
    flag <- if (missing_pct < 0.5 & most_common_pct >= 0.85 &
                length(years_with_id) / length(years_present) >= 0.85 &
                per_year_condition) {
      "good"
    } else {
      "bad"
    }
    
    tibble(
      iso                        = iso,
      id_type                    = id_type,
      missing_pct                = missing_pct,
      length_variation           = length_variation,
      most_common_length         = most_common_length,
      most_common_length_obs     = most_common_count,
      most_common_length_pct     = most_common_pct,
      most_common_length_digits  = digits_in_most_common,
      years_with_id_num              = length(years_with_id),
      total_years                = length(years_present),
      availbility_of_years       = length(years_with_id) / length(years_present) * 100,
      average_yearly_coverage    = mean(per_year_coverage_valid$coverage),
      flag                       = flag
    )
  })
  
  bind_rows(results)
}


# Create spending share calculator function 
get_buyer_filtering_share <- function(data,price_var,threshold) {
  data <- data %>%
    filter(!is.na(bidder_name) & 
             !is.na(buyer_name) & 
             !is.na(bidder_id) & 
             !is.na(buyer_id))
  
  total_spending_all <- sum(data[[price_var]], na.rm = TRUE)
  total_contract_count_all <- nrow(data)
  total_buyers_count_all <- length(unique(data$buyer_id))
  
  data <- data %>%
    mutate(
      temp_corr = ifelse(
        buyer_yearly_number_of_contracts >= threshold &
          !is.na(bidder_contract_value_share_in_yearly_buyer_spending),
        bidder_contract_value_share_in_yearly_buyer_spending, NA
      )
    )  %>%
    filter(!is.na(temp_corr))
  
  total_spending <- sum(data[[price_var]], na.rm = TRUE)
  total_contract_count <- nrow(data)
  total_buyers_count <- length(unique(data$buyer_id))
  
  share_spending <- total_spending / total_spending_all * 100
  share_contracts <- total_contract_count / total_contract_count_all * 100
  share_buyers <- total_buyers_count / total_buyers_count_all * 100
  
  return(data.frame(threshold = threshold, share_spending = share_spending, share_contracts = share_contracts, share_buyers = share_buyers))
}


# Create spending share calculator function 
get_bidder_filtering_share <- function(data, price_var ,threshold) {
  data <- data %>%
    filter(!is.na(bidder_name) & 
             !is.na(buyer_name) & 
             !is.na(bidder_id) & 
             !is.na(buyer_id))
  
  total_spending_all <- sum(data[[price_var]], na.rm = TRUE)
  total_contract_count_all <- nrow(data)
  total_bidder_count_all <- length(unique(data$bidder_id))
  
  data <- data %>%
    mutate(
      temp_corr = ifelse(
        bidder_yearly_number_of_contracts >= threshold &
          !is.na(buyer_contract_value_share_in_yearly_bidder_spending),
        buyer_contract_value_share_in_yearly_bidder_spending, NA
      )
    )  %>%
    filter(!is.na(temp_corr))
  
  total_spending <- sum(data[[price_var]], na.rm = TRUE)
  total_contract_count <- nrow(data)
  total_bidder_count <- length(unique(data$bidder_id))
  
  share_spending <- total_spending / total_spending_all * 100
  share_contracts <- total_contract_count / total_contract_count_all * 100
  share_bidders <- total_bidder_count / total_bidder_count_all * 100
  
  return(data.frame(threshold = threshold, share_spending = share_spending, share_contracts = share_contracts, share_bidders = share_bidders))
}
