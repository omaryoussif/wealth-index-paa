library(FactoMineR)
library(dplyr)

print("Starting FAMD analysis...")

replace_na_with_mean <- function(df) {
  df %>% mutate(across(everything(), ~ ifelse(is.na(.), mean(., na.rm = TRUE), .)))
}

# Function to enforce consistent signs for specific assets
enforce_sign_consistency <- function(f_k, asset_names) {
  asset_loadings <- f_k[asset_names]
  asset_loadings <- asset_loadings[!is.na(asset_loadings)]
  
  if (all(asset_loadings > 0)) {
    return(f_k)
  } else if (all(asset_loadings < 0)) {
    f_k <- -f_k
    print("Reversing signs of the key assets")
    return(f_k)
  } else {
    warning("Discordance detected in the signs of the key assets.")
    print(asset_loadings)
    stop("Please manually inspect the asset loadings.")
  }
}

# survey: "dhs" or "erf"
process_famd <- function(df, indicators, survey = "erf", year) {
  
  survey <- tolower(survey) 
  
  indicators <- indicators %>% replace_na_with_mean() %>%
    mutate(across(-memroom_HH, as.factor))
  print("HERE")
  famd <- FAMD(indicators, ncp = 1, graph = FALSE)
  
  indicators <- indicators %>% replace_na_with_mean() %>%
    mutate(across(-memroom_HH, as.numeric))
  
  p_k <- colMeans(indicators, na.rm = TRUE)
  sd_p_k <- apply(indicators, 2, sd, na.rm = TRUE)
  
  asset_stats <- data.frame(asset = names(p_k), mean = p_k, sd = sd_p_k)
  
  f_k <- famd$var$coord[, 1]
  
  assets_to_check <- c("refrg_HH", "telph_HH", "waheat_HH")
  f_k <- enforce_sign_consistency(f_k, assets_to_check)
  
  indicators_not_zero <- which(apply(indicators, 2, sum) != 0)
  asset_stats$sd <- ifelse(asset_stats$sd == 0, 1e-10, asset_stats$sd)
  
  wealth_score <- rowSums(sapply(indicators_not_zero, function(k) {
    f_k[k] * (indicators[[k]] - asset_stats$mean[k]) / asset_stats$sd[k]
  }))
  
  df <- df %>% mutate(wealth_score = wealth_score)

  percentage_variance_pc1 <- famd$eig[1, 1]
  
  country <- case_when(
    unique(df$country_HH) == 818 ~ "Egypt",
    unique(df$country_HH) == 400 ~ "Jordan",
    unique(df$country_HH) == 275 ~ "Palestine"
  )
  
  variance_explained_df <- data.frame(
    Year = year,
    Country = country,
    Percentage_Variance_PC1 = percentage_variance_pc1
  )
  write.csv(variance_explained_df, paste0("../outputs/Tables/variance_explained_", survey, "_", year, ".csv"), row.names = FALSE)
  
  if (survey == "erf") {
    urban_df <- df %>% filter(tolower(rururb_HH) == "urban")
    rural_df <- df %>% filter(tolower(rururb_HH) == "rural")
    
    if ("refugee camps" %in% tolower(unique(df$rururb_HH))) {
      refugee_df <- df %>% filter(tolower(rururb_HH) == "refugee camps")
    } else {
      refugee_df <- NULL
      message("No data points for refugee camps in this dataset.")
    }
  } else if (survey == "dhs") {
    urban_df <- df %>% filter(htype_HH == 1)
    rural_df <- df %>% filter(htype_HH == 2)
  }
  
  urban_indicators <- urban_df %>%
    select(all_of(colnames(indicators))) %>%
    replace_na_with_mean()
  rural_indicators <- rural_df %>%
    select(all_of(colnames(indicators))) %>%
    replace_na_with_mean()
  
  if (!is.null(refugee_df) && nrow(refugee_df) > 0) {
    refugee_indicators <- refugee_df %>%
      select(all_of(colnames(indicators))) %>%
      replace_na_with_mean()
    
    refugee_means <- colMeans(refugee_indicators, na.rm = TRUE)
    refugee_sd <- apply(refugee_indicators, 2, sd, na.rm = TRUE)
  } else {
    refugee_indicators <- NULL
    refugee_means <- NULL
    refugee_sd <- NULL
  }
  
  urban_means <- colMeans(urban_indicators, na.rm = TRUE)
  urban_sd <- apply(urban_indicators, 2, sd, na.rm = TRUE)
  urban_sd <- ifelse(urban_sd == 0, 1e-10, urban_sd)
  
  rural_means <- colMeans(rural_indicators, na.rm = TRUE)
  rural_sd <- apply(rural_indicators, 2, sd, na.rm = TRUE)
  rural_sd <- ifelse(rural_sd == 0, 1e-10, rural_sd)
  
  if (!is.null(refugee_indicators)) {
    
    refugee_indicators <- refugee_indicators %>% replace_na_with_mean() %>%
      mutate(across(-memroom_HH, as.factor))
    
    refugee_famd <- FAMD(refugee_indicators, ncp = 1, graph = FALSE)
    
    refugee_indicators <- refugee_indicators %>% replace_na_with_mean() %>%
      mutate(across(-memroom_HH, as.numeric))
    
    f_k_refugee <- refugee_famd$var$coord[, 1]
    
    f_k_refugee <- enforce_sign_consistency(f_k_refugee, assets_to_check)
    
    indicators_not_zero_refugee <- which(apply(refugee_indicators, 2, sum) != 0)
    
    # In Palestine, everyone in camps has electricity, which yields a standard deviation of 0, so I replace it with a tiny number to not divide by 0
    refugee_sd <- ifelse(refugee_sd == 0, 1e-10, refugee_sd)
    
    wealth_score_refugee <- rowSums(sapply(indicators_not_zero_refugee, function(k) {
      f_k_refugee[k] * (refugee_indicators[[k]] - refugee_means[k]) / refugee_sd[k]
    }))
    
    refugee_df <- refugee_df %>% mutate(refugee_wealth_score = wealth_score_refugee)
  } else {
    message("No data for refugee camps, skipping refugee FAMD.")
  }
  
  urban_indicators <- urban_indicators %>% replace_na_with_mean() %>%
    mutate(across(-memroom_HH, as.factor))
  
  urban_famd <- FAMD(urban_indicators, ncp = 1, graph = FALSE)
  
  urban_indicators <- urban_indicators %>% replace_na_with_mean() %>%
    mutate(across(-memroom_HH, as.numeric))
  
  f_k_urban <- urban_famd$var$coord[, 1]
  f_k_urban <- enforce_sign_consistency(f_k_urban, assets_to_check)
  
  indicators_not_zero_urban <- which(apply(urban_indicators, 2, sum) != 0)
  wealth_score_urban <- rowSums(sapply(indicators_not_zero_urban, function(k) {
    f_k_urban[k] * (urban_indicators[[k]] - urban_means[k]) / urban_sd[k]
  }))
  urban_df <- urban_df %>% mutate(urban_wealth_score = wealth_score_urban)
  
  rural_indicators <- rural_indicators %>% replace_na_with_mean() %>%
    mutate(across(-memroom_HH, as.factor))
  
  rural_famd <- FAMD(rural_indicators, ncp = 1, graph = FALSE)
  
  rural_indicators <- rural_indicators %>% replace_na_with_mean() %>%
    mutate(across(-memroom_HH, as.numeric))
  
  f_k_rural <- rural_famd$var$coord[, 1]
  f_k_rural <- enforce_sign_consistency(f_k_rural, assets_to_check)
  
  indicators_not_zero_rural <- which(apply(rural_indicators, 2, sum) != 0)
  wealth_score_rural <- rowSums(sapply(indicators_not_zero_rural, function(k) {
    f_k_rural[k] * (rural_indicators[[k]] - rural_means[k]) / rural_sd[k]
  }))
  rural_df <- rural_df %>% mutate(rural_wealth_score = wealth_score_rural)
  urban_model <- lm(wealth_score ~ urban_wealth_score, data = urban_df)
  rural_model <- lm(wealth_score ~ rural_wealth_score, data = rural_df)
  
  if (!is.null(refugee_df)) {
    refugee_model <- lm(wealth_score ~ refugee_wealth_score, data = refugee_df)
  } else {
    refugee_model <- NULL
  }

  urban_constant <- coef(urban_model)[1]
  urban_coefficient <- coef(urban_model)[2]
  rural_constant <- coef(rural_model)[1]
  rural_coefficient <- coef(rural_model)[2]
  
  if (!is.null(refugee_model)) {
    refugee_constant <- coef(refugee_model)[1]
    refugee_coefficient <- coef(refugee_model)[2]
  } else {
    refugee_constant <- NA
    refugee_coefficient <- NA
    message("No refugee model found, setting refugee constants and coefficients to NA.")
  }
  
  print(paste("Urban constant: ", urban_constant))
  print(paste("Urban coefficient: ", urban_coefficient))
  print(paste("Rural constant: ", rural_constant))
  print(paste("Rural coefficient: ", rural_coefficient))
  print(paste("Refugee Camps constant: ", refugee_constant))
  print(paste("Refugee Camps coefficient: ", refugee_coefficient))
  
  # Compute composite wealth score
  if (survey == "erf") {
    # Join urban and rural wealth scores
    df <- df %>%
      left_join(urban_df %>% select(caseser, urban_wealth_score), by = "caseser") %>%
      left_join(rural_df %>% select(caseser, rural_wealth_score), by = "caseser")
    
    # Conditionally join refugee wealth score if refugee_df exists
    if (!is.null(refugee_df)) {
      df <- df %>%
        left_join(refugee_df %>% select(caseser, refugee_wealth_score), by = "caseser")
    }
    
    # Mutate composite wealth score based on rural, urban, and refugee
    df <- df %>%
      # Ensure the refugee_wealth_score column exists
      mutate(refugee_wealth_score = if ("refugee_wealth_score" %in% colnames(.)) refugee_wealth_score else NA_real_) %>%
      
      # Now, calculate the composite_wealth_score
      mutate(composite_wealth_score = case_when(
        tolower(rururb_HH) == "urban" ~ (urban_constant + urban_coefficient * urban_wealth_score),
        tolower(rururb_HH) == "rural" ~ (rural_constant + rural_coefficient * rural_wealth_score),
        tolower(rururb_HH) == "refugee camps" ~ (refugee_constant + refugee_coefficient * refugee_wealth_score)
      ))
    
  } else if (survey == "dhs") {
    df <- df %>%
      left_join(urban_df %>% select(caseser, urban_wealth_score), by = "caseser") %>%
      left_join(rural_df %>% select(caseser, rural_wealth_score), by = "caseser") %>%
      mutate(composite_wealth_score = ifelse(
        htype_HH == 1,
        (urban_constant + urban_coefficient * urban_df$urban_wealth_score),
        (rural_constant + rural_coefficient * rural_df$rural_wealth_score))
      )
  }
  
  # Normalize Composite Wealth Scores
  df <- df %>%
    mutate(composite_wealth_score = (composite_wealth_score - mean(composite_wealth_score)) / sd(composite_wealth_score))
  print("FAMD analysis complete")
  return(df)
}
