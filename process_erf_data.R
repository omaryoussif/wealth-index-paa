library(haven)
library(dplyr)
library(FactoMineR)
library(tidyverse)
library(survey)

# Get all prerequisite data from data.R
source("data.R")

# Define the path to ERF data
folder_path <- "../data/ERF/"

# List of dataset file names
files <- list(
  "Egypt99-HH-V2.dta" = "Egypt99-IND-V2.dta",
  "Egypt04-HH-V2.dta" = "Egypt04-IND-V2.dta",
  "Egypt08-HH-V2.dta" = "Egypt08-IND-V2.dta",
  "Egypt10-HH-V2.dta" = "Egypt10-IND-V2.dta",
  "Egypt12-HH-V2.dta" = "Egypt12-IND-V2.dta",
  "Egypt15-HH-V3.dta" = "Egypt15-IND-V3.dta",
  "Egypt17-HH-V3.dta" = "Egypt17-IND-V3.dta",
  "Egypt19-HH-V3.dta" = "Egypt19-IND-V3.dta",
  "Jordan02-HH-V2.dta" = "Jordan02-IND-V2.dta",
  "Jordan06-HH-V2.dta" = "Jordan06-IND-V2.dta",
  "Jordan08-HH-V2.dta" = "Jordan08-IND-V2.dta",
  "Jordan10-HH-V2.dta" = "Jordan10-IND-V2.dta",
  "Jordan13-HH-V4.dta" = "Jordan13-IND-V4.dta",
  "Palestine10-HH-V2.dta" = "Palestine10-IND-V2.dta",
  "Palestine11-HH-V2.dta" = "Palestine11-IND-V2.dta"
)

# Function to load and assign country-specific variables
load_country_specific_data <- function(country) {
  country_data <- list()
  
  if (country == "Egypt") {
    country_data$gini <- egypt_gini
    country_data$consume <- egypt_consume
    country_data$gdp <- egypt_gdp
    country_data$region_mappings <- egypt_region_mappings
    country_data$exchange_rate <- usd_egp
    
  } else if (country == "Jordan") {
    country_data$gini <- jordan_gini
    country_data$consume <- jordan_consume
    country_data$gdp <- jordan_gdp
    country_data$region_mappings <- jordan_region_mappings
    country_data$exchange_rate <- usd_jod
  } else if (country == "Palestine") {
    country_data$gini <- palestine_gini
    country_data$consume <- palestine_consume
    country_data$gdp <- palestine_gdp
    country_data$region_mappings <- palestine_region_mappings
    country_data$exchange_rate <- usd_ils
  }
  
  return(country_data)
}

# Change the indicator for rural/urban (rururb) and governorates (reg) to be in English
# Standardizes all Egyptian governorates to the DHS 2008 definition/classifications (and also matches capitalization for Jordan and Palestine)

map_and_reassign <- function(data, country_data) {
  # Extract the mapping for the specific year
  year_mapping <- country_data$region_mappings[[as.character(unique(data$year_HH))]]
  
  # Ensure 'reg' is properly formatted and map regions using country-specific mappings
  data$reg_HH <- str_to_title(as_factor(data$reg_HH))
  data$reg_HH <- factor(data$reg_HH, levels = names(year_mapping), labels = year_mapping)
  
  # Map the rural/urban/refugee camps classifications
  data$rururb_HH <- factor(data$rururb_HH, levels = c(2, 1, 0), labels = c("Refugee Camps", "Urban", "Rural"))
  
  return(data)
}

# Process each dataset
process_dataset <- function(hh_file, in_file, year) {
  
  # Read the ERF data
  ERF_HH <- read_dta(file.path(folder_path, hh_file))
  # ERF_IN <- read_dta(file.path(folder_path, in_file))

  
  # This step needs a little explaining. The DHS Wealth Index does this to combine
  # individual data and household data, but there is no use out of the individual
  # data in specifically Egypt by the DHS. We decided to keep it because it 
  # doesn't necessarily cause issues and to keep it similar to DHS. Our guess is
  # that they do use this data in some countries at some times, but in Egypt, they
  # didn't. We also think that there is no way someone can access the household
  # data without having access to the individual one, so it doesn't make it more
  # difficult to run.
  
  # ERF Data cleaning and merging steps and mapping regions and converting variables
  ERF_HH_renamed <- ERF_HH %>% rename_with(~ paste0(., "_HH"), -caseser)
  erf <- ERF_HH_renamed
  
  country <- case_when(
      erf$country_HH == 818 ~ "Egypt",
      erf$country_HH == 400 ~ "Jordan",
      erf$country_HH == 275 ~ "Palestine") %>% unique()
  
  if (country == "Egypt" && year == 2019) {
    area_labels <- c(
      "1"  = "Urban Governorates",
      "2"  = "Urban Lower Egypt",
      "3"  = "Rural Lower Egypt",
      "4"  = "Urban Upper Egypt",
      "5"  = "Rural Upper Egypt",
      "41" = "Frontier Governorates"
    )
    erf$reg_HH <- factor(erf$area_HH, levels = names(area_labels), labels = area_labels)
  }
  country_data <- load_country_specific_data(country)
  erf <- map_and_reassign(erf, country_data)
  
  erf <- erf %>%
    mutate(country = case_when(
      country_HH == 818 ~ "Egypt",
      country_HH == 400 ~ "Jordan",
      country_HH == 275 ~ "Palestine"))
  
  
  # Additional processing (creating dichotomous variables) for all ERF data
  
  # Generalized to handle different countries in the ERF surveys
  process_erf_dataset <- function(erf, country) {
    
    # Initialize columns that may be used across all countries
    erf <- erf %>%
      mutate(DOMESTIC = 0, LAND = 0, HOUSE = 0)
    
    if (country == "Egypt") {
      # Egypt-specific processing
      if ("hnum_HH" %in% colnames(erf) & "room_HH" %in% colnames(erf)) {
        erf <- erf %>% mutate(memroom_HH = hnum_HH / room_HH)
      }
      
      if ("wat_HH" %in% colnames(erf)) {
        erf <- erf %>%
          mutate(wat_1_HH = ifelse(wat_HH == 1, 1, 0),
                 wat_2_HH = ifelse(wat_HH == 2, 1, 0),
                 wat_3_HH = ifelse(wat_HH == 3, 1, 0),
                 wat_4_HH = ifelse(wat_HH == 4, 1, 0),
                 wat_5_HH = ifelse(wat_HH == 5, 1, 0))
      }
      
      if ("toif_HH" %in% colnames(erf)) {
        erf <- erf %>%
          mutate(toif_1_HH = ifelse(toif_HH == 1, 1, 0),
                 toif_2_HH = ifelse(toif_HH == 2, 1, 0),
                 toif_3_HH = ifelse(toif_HH == 3, 1, 0))
      }
      
      if ("toif_sh_HH" %in% colnames(erf)) {
        erf <- erf %>%
          mutate(toif_sh_1_HH = ifelse(toif_sh_HH == 1, 1, 0),
                 toif_sh_2_HH = ifelse(toif_sh_HH == 2, 1, 0),
                 toif_sh_3_HH = ifelse(toif_sh_HH == 3, 1, 0))
      }
      
      if ("grbg_dsp_HH" %in% colnames(erf)) {
        erf <- erf %>%
          mutate(grbg_dsp_100_HH = ifelse(grbg_dsp_HH == 100, 1, 0),
                 grbg_dsp_110_HH = ifelse(grbg_dsp_HH == 110, 1, 0),
                 grbg_dsp_120_HH = ifelse(grbg_dsp_HH == 120, 1, 0),
                 grbg_dsp_130_HH = ifelse(grbg_dsp_HH == 130, 1, 0),
                 grbg_dsp_200_HH = ifelse(grbg_dsp_HH == 200, 1, 0),
                 grbg_dsp_210_HH = ifelse(grbg_dsp_HH == 210, 1, 0),
                 grbg_dsp_220_HH = ifelse(grbg_dsp_HH == 220, 1, 0),
                 grbg_dsp_300_HH = ifelse(grbg_dsp_HH == 300, 1, 0),
                 grbg_dsp_400_HH = ifelse(grbg_dsp_HH == 400, 1, 0),
                 grbg_dsp_500_HH = ifelse(grbg_dsp_HH == 500, 1, 0),
                 grbg_dsp_600_HH = ifelse(grbg_dsp_HH == 600, 1, 0),
                 grbg_dsp_700_HH = ifelse(grbg_dsp_HH == 700, 1, 0),
                 grbg_dsp_710_HH = ifelse(grbg_dsp_HH == 710, 1, 0),
                 grbg_dsp_720_HH = ifelse(grbg_dsp_HH == 720, 1, 0),
                 grbg_dsp_730_HH = ifelse(grbg_dsp_HH == 730, 1, 0))
      }
      
    } else if (country == "Jordan") {
      # Jordan-specific processing
      if ("hnum_HH" %in% colnames(erf) & "room_HH" %in% colnames(erf)) {
        erf <- erf %>% mutate(memroom_HH = hnum_HH / room_HH)
      }
      
      if ("wat_HH" %in% colnames(erf)) {
        erf <- erf %>%
          mutate(wat_1_HH = ifelse(wat_HH == 1, 1, 0),
                 wat_2_HH = ifelse(wat_HH == 2, 1, 0),
                 wat_3_HH = ifelse(wat_HH == 3, 1, 0),
                 wat_4_HH = ifelse(wat_HH == 4, 1, 0),
                 wat_5_HH = ifelse(wat_HH == 5, 1, 0))
      }
      
      if ("toif_HH" %in% colnames(erf)) {
        erf <- erf %>%
          mutate(toif_1_HH = ifelse(toif_HH == 1, 1, 0),
                 toif_2_HH = ifelse(toif_HH == 2, 1, 0),
                 toif_3_HH = ifelse(toif_HH == 3, 1, 0))
      }
      
      if ("toif_sh_HH" %in% colnames(erf)) {
        erf <- erf %>%
          mutate(toif_sh_1_HH = ifelse(toif_sh_HH == 1, 1, 0),
                 toif_sh_2_HH = ifelse(toif_sh_HH == 2, 1, 0),
                 toif_sh_3_HH = ifelse(toif_sh_HH == 3, 1, 0))
      }
      
      if ("grbg_dsp_HH" %in% colnames(erf)) {
        erf <- erf %>%
          mutate(grbg_dsp_100_HH = ifelse(grbg_dsp_HH == 100, 1, 0),
                 grbg_dsp_110_HH = ifelse(grbg_dsp_HH == 110, 1, 0),
                 grbg_dsp_120_HH = ifelse(grbg_dsp_HH == 120, 1, 0),
                 grbg_dsp_130_HH = ifelse(grbg_dsp_HH == 130, 1, 0),
                 grbg_dsp_200_HH = ifelse(grbg_dsp_HH == 200, 1, 0),
                 grbg_dsp_210_HH = ifelse(grbg_dsp_HH == 210, 1, 0),
                 grbg_dsp_220_HH = ifelse(grbg_dsp_HH == 220, 1, 0),
                 grbg_dsp_300_HH = ifelse(grbg_dsp_HH == 300, 1, 0),
                 grbg_dsp_400_HH = ifelse(grbg_dsp_HH == 400, 1, 0),
                 grbg_dsp_500_HH = ifelse(grbg_dsp_HH == 500, 1, 0),
                 grbg_dsp_600_HH = ifelse(grbg_dsp_HH == 600, 1, 0),
                 grbg_dsp_700_HH = ifelse(grbg_dsp_HH == 700, 1, 0),
                 grbg_dsp_710_HH = ifelse(grbg_dsp_HH == 710, 1, 0),
                 grbg_dsp_720_HH = ifelse(grbg_dsp_HH == 720, 1, 0),
                 grbg_dsp_730_HH = ifelse(grbg_dsp_HH == 730, 1, 0))
      }
      
      # Add any other transformations for Jordan
    } else if (country == "Palestine") {
      # Palestine-specific processing
      if ("hnum_HH" %in% colnames(erf) & "room_HH" %in% colnames(erf)) {
        erf <- erf %>% mutate(memroom_HH = hnum_HH / room_HH)
      }
      
      if ("wat_HH" %in% colnames(erf)) {
        erf <- erf %>%
          mutate(wat_1_HH = ifelse(wat_HH == 1, 1, 0),
                 wat_2_HH = ifelse(wat_HH == 2, 1, 0),
                 wat_3_HH = ifelse(wat_HH == 3, 1, 0),
                 wat_4_HH = ifelse(wat_HH == 4, 1, 0),
                 wat_5_HH = ifelse(wat_HH == 5, 1, 0))
      }
      
      if ("toif_HH" %in% colnames(erf)) {
        erf <- erf %>%
          mutate(toif_1_HH = ifelse(toif_HH == 1, 1, 0),
                 toif_2_HH = ifelse(toif_HH == 2, 1, 0),
                 toif_3_HH = ifelse(toif_HH == 3, 1, 0))
      }
      
      if ("toif_sh_HH" %in% colnames(erf)) {
        erf <- erf %>%
          mutate(toif_sh_1_HH = ifelse(toif_sh_HH == 1, 1, 0),
                 toif_sh_2_HH = ifelse(toif_sh_HH == 2, 1, 0),
                 toif_sh_3_HH = ifelse(toif_sh_HH == 3, 1, 0))
      }
      
      if ("grbg_dsp_HH" %in% colnames(erf)) {
        erf <- erf %>%
          mutate(grbg_dsp_100_HH = ifelse(grbg_dsp_HH == 100, 1, 0),
                 grbg_dsp_110_HH = ifelse(grbg_dsp_HH == 110, 1, 0),
                 grbg_dsp_120_HH = ifelse(grbg_dsp_HH == 120, 1, 0),
                 grbg_dsp_130_HH = ifelse(grbg_dsp_HH == 130, 1, 0),
                 grbg_dsp_200_HH = ifelse(grbg_dsp_HH == 200, 1, 0),
                 grbg_dsp_210_HH = ifelse(grbg_dsp_HH == 210, 1, 0),
                 grbg_dsp_220_HH = ifelse(grbg_dsp_HH == 220, 1, 0),
                 grbg_dsp_300_HH = ifelse(grbg_dsp_HH == 300, 1, 0),
                 grbg_dsp_400_HH = ifelse(grbg_dsp_HH == 400, 1, 0),
                 grbg_dsp_500_HH = ifelse(grbg_dsp_HH == 500, 1, 0),
                 grbg_dsp_600_HH = ifelse(grbg_dsp_HH == 600, 1, 0),
                 grbg_dsp_700_HH = ifelse(grbg_dsp_HH == 700, 1, 0),
                 grbg_dsp_710_HH = ifelse(grbg_dsp_HH == 710, 1, 0),
                 grbg_dsp_720_HH = ifelse(grbg_dsp_HH == 720, 1, 0),
                 grbg_dsp_730_HH = ifelse(grbg_dsp_HH == 730, 1, 0))
      }
    }
    return(erf)
  }
  
  # Run the post-processing on whatever country the data is in right now
  erf <- process_erf_dataset(erf, country)
  
  
  
  
  # ********MOST IMPORTANT PART OF THE CODE********
  # Define indicator variables
  
  # I also add "_HH" to any data variables coming from the household survey and 
  # "_IN" to any variables from individuals in the survey (not used in this 
  # use-case).
  
  get_country_indicators <- function(country) {
    if (country == "Egypt") {
      return(c("memroom_HH", "elect_HH", "telv_HH", "refrg_HH", "mbcycle_HH", 
               "car_HH", "telph_HH", "player_HH", "computer_HH", "sewing_HH", 
               "fan_HH", "cond_HH", "satd_rec_HH", "waheat_HH", "dshwsh_HH", 
               "wash_HH", "wat_1_HH", "wat_2_HH", "wat_3_HH", "wat_4_HH", 
               "wat_5_HH", "toif_1_HH", "toif_2_HH", "toif_3_HH", "toif_sh_1_HH", 
               "toif_sh_2_HH", "toif_sh_3_HH", "grbg_dsp_100_HH", "grbg_dsp_110_HH", 
               "grbg_dsp_120_HH", "grbg_dsp_130_HH", "grbg_dsp_200_HH", 
               "grbg_dsp_210_HH", "grbg_dsp_220_HH", "grbg_dsp_300_HH", 
               "grbg_dsp_400_HH", "grbg_dsp_500_HH", "grbg_dsp_600_HH", 
               "grbg_dsp_700_HH", "grbg_dsp_710_HH", "grbg_dsp_720_HH", "grbg_dsp_730_HH"))
      
    } else if (country == "Jordan") {
      return(c("memroom_HH", "elect_HH", "telv_HH", "refrg_HH", "mbcycle_HH", 
               "car_HH", "telph_HH", "player_HH", "computer_HH", "sewing_HH", 
               "fan_HH", "cond_HH", "satd_rec_HH", "waheat_HH", "dshwsh_HH", 
               "wash_HH", "wat_1_HH", "wat_2_HH", "wat_3_HH", "wat_4_HH", 
               "wat_5_HH", "toif_1_HH", "toif_2_HH", "toif_3_HH", "toif_sh_1_HH", 
               "toif_sh_2_HH", "toif_sh_3_HH", "grbg_dsp_100_HH", "grbg_dsp_110_HH", 
               "grbg_dsp_120_HH", "grbg_dsp_130_HH", "grbg_dsp_200_HH", 
               "grbg_dsp_210_HH", "grbg_dsp_220_HH", "grbg_dsp_300_HH", 
               "grbg_dsp_400_HH", "grbg_dsp_500_HH", "grbg_dsp_600_HH", 
               "grbg_dsp_700_HH", "grbg_dsp_710_HH", "grbg_dsp_720_HH", "grbg_dsp_730_HH"))
      
    } else if (country == "Palestine") {
      return(c("memroom_HH", "elect_HH", "telv_HH", "refrg_HH", "mbcycle_HH", 
               "car_HH", "telph_HH", "player_HH", "computer_HH", "sewing_HH", 
               "fan_HH", "cond_HH", "satd_rec_HH", "waheat_HH", "dshwsh_HH", 
               "wash_HH", "wat_1_HH", "wat_2_HH", "wat_3_HH", "wat_4_HH", 
               "wat_5_HH", "toif_1_HH", "toif_2_HH", "toif_3_HH", "toif_sh_1_HH", 
               "toif_sh_2_HH", "toif_sh_3_HH", "grbg_dsp_100_HH", "grbg_dsp_110_HH", 
               "grbg_dsp_120_HH", "grbg_dsp_130_HH", "grbg_dsp_200_HH", 
               "grbg_dsp_210_HH", "grbg_dsp_220_HH", "grbg_dsp_300_HH", 
               "grbg_dsp_400_HH", "grbg_dsp_500_HH", "grbg_dsp_600_HH", 
               "grbg_dsp_700_HH", "grbg_dsp_710_HH", "grbg_dsp_720_HH", "grbg_dsp_730_HH"))
    } else {
      stop("Country not recognized!")
    }
  }
  
  # Select the indicators that are available in dataset 
  # (some are randomly missing sometimes, this prevents a crash/error)
  indicators <- get_country_indicators(country)
  existing_indicators <- indicators[indicators %in% colnames(erf)]
  missing_indicators <- setdiff(indicators, existing_indicators)
  
  if (length(missing_indicators) > 0) {
    print(paste("Missing indicators in", country, "for year", year, ":", paste(missing_indicators, collapse = ", ")))
  }
  
  # Select existing indicator variables
  assets <- erf %>% select(all_of(existing_indicators))
  

  
  
  

  # Run PCA analysis by calling the perform_pca function (from the PCA script)
  
  # Alternatively, you can choose famd_analysis and call process_famd to do the
  # same type of processing but using FAMD instead of PCA. This is not used by
  # DHS, but is explored as an alternative  in my undergraduate thesis that is 
  # available upon request.
  
  source("pca_analysis.R")
  #source("famd_analysis.R")
  
  erf <- process_pca(df = erf, indicators = assets, 
                       survey = "erf", year = year)

  
  
  # Country-specific Gini, consumption, and GDP handling
  sigma <- sqrt(2) * qnorm((1 + country_data$gini$rate) / 2)
  mu <- log(country_data$consume$rate) - (sigma^2 / 2)
  
  # Generate a strata for the centiles
  strata <- erf %>%
    select(reg_HH, rururb_HH) %>%
    distinct() %>%
    mutate(strata = row_number())
  
  erf <- erf %>%
    left_join(strata, by = c("reg_HH", "rururb_HH"))
  
  # Remove NA values for totdinc (seemingly just 3 cases)
  erf <- erf %>%
    filter(!is.na(totdinc_HH)) %>% filter(!is.na(totexp_HH))
  
  
  
  # Post-processing to calculate centiles and other metrics
  erf_design <- svydesign(id = ~1, strata = ~strata, data = erf, weights = ~hweight_HH)
  
  income_centile <- svyquantile(~totdinc_HH, erf_design, quantiles = seq(0, 1, by = 0.01))
  income_centile <- income_centile$totdinc_HH[, "quantile"]
  
  wealth_centile <- svyquantile(~wealth_score, erf_design, quantiles = seq(0, 1, by = 0.01))
  wealth_centile <- wealth_centile$wealth_score[, 1]

  comp_wealth_centile <- svyquantile(~composite_wealth_score, erf_design, quantiles = seq(0, 1, by = 0.01))
  comp_wealth_centile <- comp_wealth_centile$composite_wealth_score[, "quantile"]
  expense_centile <- svyquantile(~totexp_HH, erf_design, quantiles = seq(0, 1, by = 0.01))

  expense_centile <- expense_centile$totexp_HH[, "quantile"]
  
  # Additional centile calculations and normalizing wealth scores
  # Predicted income based on wealth centiles
  mu_curr <- mu[which(country_data$gdp$year == year)]
  sigma_curr <- sigma[which(country_data$gdp$year == year)]
  hnum_curr <- svymean(~hnum_HH, erf_design, na.rm = TRUE)
  
  income_distribution <- qlnorm(seq(0, 1, by = 0.01), meanlog = mu_curr, sdlog = sigma_curr) * hnum_curr # Using this to scale up 
  
  # Map the wealth percentile directly to the corresponding income percentile in the income distribution
  erf <- erf %>%
    mutate(
      predicted_income_HH = income_distribution[apply(abs(outer(composite_wealth_score, comp_wealth_centile, "-")), 1, which.min)]
    )
  
  
  
  # Handle potential NA or Inf values in predicted_income_HH
  erf <- erf %>%
    mutate(predicted_income_HH = ifelse(is.infinite(predicted_income_HH) | is.na(predicted_income_HH), NA, predicted_income_HH))
  
  # Remove rows with NA or Inf in predicted_income_HH
  initial_row_count <- nrow(erf)
  erf <- erf %>%
    filter(!is.na(predicted_income_HH) & is.finite(predicted_income_HH))
  final_row_count <- nrow(erf)
  rows_filtered_out <- initial_row_count - final_row_count
  
  # Print the information about the filtering process for transparency
  print(paste("Year:", year, "- Rows filtered out in", country, "due to NA or Inf in predicted_income_HH:", rows_filtered_out))
  
  
  
  # Calculate the weighted centiles for predicted income with strata
  strata <- erf %>%
    select(reg_HH, rururb_HH) %>%
    distinct() %>%
    mutate(strata = row_number())
  
  erf_design <- svydesign(id = ~1, strata = ~strata, data = erf, weights = ~hweight_HH)
  predicted_income_centile <- svyquantile(~predicted_income_HH, erf_design, quantiles = seq(0, 1, by = 0.01))
  predicted_income_centile <- predicted_income_centile$predicted_income_HH[, "quantile"]
  
  # Select relevant columns and add year column (original dataset has ~220 columns)
  relevant_columns <- c("country", "caseser", "hnum_HH", "totexp_HH", "totdinc_HH", "reg_HH",
                        "rururb_HH", "hweight_HH", "wealth_score", "composite_wealth_score", "predicted_income_HH")
  relevant_columns <- relevant_columns[relevant_columns %in% colnames(erf)]
  
  erf <- erf %>%
    select(all_of(relevant_columns)) %>%
    mutate(year = year)
  
  # Finding the closest centile for income, predicted income, expenses, and wealth score
  erf <- erf %>%
    rowwise() %>%
    mutate(
      income_centile = which.min(abs(income_centile - totdinc_HH)) - 1,
      expense_centile = which.min(abs(expense_centile - totexp_HH)) - 1,
      predicted_income_centile = which.min(abs(predicted_income_centile - predicted_income_HH)) - 1,
      wealth_centile = which.min(abs(wealth_centile - wealth_score)) - 1,
      comp_wealth_centile = which.min(abs(comp_wealth_centile - composite_wealth_score)) - 1
    ) %>%
    ungroup()
  
  # Convert to USD (of the year the survey is in) and finalize the processing
  erf <- erf %>%
    left_join(country_data$exchange_rate, by = "year") %>%
    mutate(totexp_HH = totexp_HH / rate,
           totdinc_HH = totdinc_HH / rate) %>%
    select(-rate)
  
  # Convert whatever year it is to 2020 USD
  erf <- erf %>%
    left_join(usd_cpi_data %>% select(year, conversion_factor_2020), by = "year") %>%
    mutate(totexp_HH = totexp_HH / conversion_factor_2020,
           totdinc_HH = totdinc_HH / conversion_factor_2020) %>%
    select(-conversion_factor_2020)
  
  return(erf)
}

# Loop through each year and process the corresponding datasets
results <- list()
for (hh_file in names(files)) {
  in_file <- files[[hh_file]]
  year <- as.numeric(str_extract(hh_file, "\\d{2}"))
  if (year < 50) {
    year <- year + 2000
  } else {
    year <- year + 1900
  }
  results[[hh_file]] <- process_dataset(hh_file, in_file, year)
}

# Combine results into a single data frame if necessary (done)
final_erf_result <- bind_rows(results)

# Fix bug with 6 Of October (Egyptian governorate) mapping being NA in 2010 when 
# it should be Giza (not best way, but works and I don't expect variability)
final_erf_result$reg_HH <- as.factor(ifelse(
  final_erf_result$country == "Egypt" & is.na(final_erf_result$reg_HH),
  "Giza",
  as.character(final_erf_result$reg_HH)
))



# Save the final ERF data
final_erf_result <- final_erf_result %>%
  select(
    year,
    country,
    reg_HH,
    rururb_HH,
    hweight_HH,
    caseser,
    hnum_HH,
    totexp_HH,
    totdinc_HH,
    wealth_score,
    composite_wealth_score,
    predicted_income_HH,
    income_centile,
    expense_centile,
    predicted_income_centile,
    wealth_centile,
    comp_wealth_centile)

write.csv(final_erf_result, "../outputs/Dataframes/erf_processed.csv", row.names = FALSE)



#################
## Data checks ##
#################

# Check for correlation between wealth_score and composite_wealth_score for each year
correlation_check <- final_erf_result %>%
  group_by(year, rururb_HH) %>%
  summarise(correlation = cor(income_centile, predicted_income_centile, use = "complete.obs"))

print(correlation_check)


# Look at histogram of wealth_score and composite_wealth_score for each year
final_erf_result %>%
  ggplot(aes(x = wealth_score, fill = rururb_HH)) +
  geom_histogram(bins = 50) +
  facet_wrap(~year, scales = "free") +
  labs(title = "Histogram of wealth_score for each year")

final_erf_result %>%
  ggplot(aes(x = composite_wealth_score, fill = rururb_HH)) +
  geom_histogram(bins = 50) +
  facet_wrap(~year, scales = "free") +
  labs(title = "Histogram of composite_wealth_score for each year")
