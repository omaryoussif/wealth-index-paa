library(dplyr)
library(ggplot2)
library(gridExtra)

print("Starting visualizations for graphs...")

# Load the data
erf_processed <- read.csv("../outputs/Dataframes/erf_processed.csv")

loess_control <- loess.control(surface = "direct")

# Loop through each country and generate separate PDFs for each country
for (country in unique(erf_processed$country)) {
  
  # Filter data by country
  filtered_result <- erf_processed %>%
    filter(totdinc_HH <= quantile(totdinc_HH, 0.99) & 
             totexp_HH <= quantile(totexp_HH, 0.99) & 
             predicted_income_HH <= quantile(predicted_income_HH, 0.99) & 
             wealth_centile != 100 & country == !!country)
  
  filtered_result_percentile <- erf_processed %>%
    filter(income_centile != 100 & 
             expense_centile != 100 & 
             predicted_income_centile != 100 & 
             wealth_centile != 100 & country == !!country)
  
  suppressMessages({
    
    ## PERCENTILE GRAPHS ##
    
    ## FULLY FACETTED (PERCENTILE)
    
    # Income to Expenditures - Percentile Fully Facetted Comparison Graph
    pdf(paste0("../outputs/Graphs/Percentile/Income to Expenditures - Percentile Fully Facetted Comparison_", country, ".pdf"), width = 15, height = 12)
    
    for (yr in unique(filtered_result_percentile$year)) {
      data_year <- filtered_result_percentile %>% filter(year == yr)
      p <- ggplot(data = data_year, mapping = aes(x = expense_centile, y = income_centile)) +
        geom_point(alpha = 0.25) +
        geom_smooth(method = "loess", color = "blue", method.args = list(control = loess.control(surface = "direct"))) +
        geom_abline(intercept = 0, slope = 1, color = "red", linetype = "dashed") +
        facet_wrap(~ reg_HH + rururb_HH) +
        theme_minimal() +
        guides(color = "none") +
        labs(title = paste("Reported Income Centile Compared to Reported Expenditures Centile in", country, "Households in", yr, "(FAMD)"),
             subtitle = "Data sourced from local government surveys, standardized to 2020 USD",
             x = "Household Annual Reported Expenditures (%)",
             y = "Household Annual Reported Income (%)")
      print(p)
    }
    dev.off()
    
    # Income to Asset - Percentile Fully Facetted Comparison Graph
    pdf(paste0("../outputs/Graphs/Percentile/Income to Asset - Percentile Fully Facetted Comparison_", country, ".pdf"), width = 15, height = 12)
    
    for (yr in unique(filtered_result_percentile$year)) {
      data_year <- filtered_result_percentile %>% filter(year == yr)
      p <- ggplot(data = data_year, mapping = aes(x = predicted_income_centile, y = income_centile)) +
        geom_point(alpha = 0.25) +
        geom_smooth(method = "loess", color = "blue", method.args = list(control = loess.control(surface = "direct"))) +
        geom_abline(intercept = 0, slope = 1, color = "red", linetype = "dashed") +
        facet_wrap(~ reg_HH + rururb_HH) +
        theme_minimal() +
        guides(color = "none") +
        labs(title = paste("Reported Income Centile Compared to Wealth Index (PCA)'s Predicted Income Centile in", country, "Households in", yr, "(FAMD)"),
             subtitle = "Data sourced from local government surveys, standardized to 2020 USD",
             x = "Household Annual Predicted Income (%)",
             y = "Household Annual Reported Income (%)")
      print(p)
    }
    dev.off()
    
    # Asset to Expenditures - Percentile Fully Facetted Comparison Graph
    pdf(paste0("../outputs/Graphs/Percentile/Asset to Expenditures - Percentile Fully Facetted Comparison_", country, ".pdf"), width = 15, height = 12)
    
    for (yr in unique(filtered_result_percentile$year)) {
      data_year <- filtered_result_percentile %>% filter(year == yr)
      p <- ggplot(data = data_year, mapping = aes(x = predicted_income_centile, y = expense_centile)) +
        geom_point(alpha = 0.25) +
        geom_smooth(method = "loess", color = "blue", method.args = list(control = loess.control(surface = "direct"))) +
        geom_abline(intercept = 0, slope = 1, color = "red", linetype = "dashed") +
        facet_wrap(~ reg_HH + rururb_HH) +
        theme_minimal() +
        guides(color = "none") +
        labs(title = paste("Reported Expenditures Centile Compared to Wealth Index (PCA)'s Predicted Income Centile in", country, "Households in", yr, "(FAMD)"),
             subtitle = "Data sourced from local government surveys, standardized to 2020 USD",
             x = "Household Annual Predicted Income (%)",
             y = "Household Annual Reported Expenditures (%)")
      print(p)
    }
    dev.off()
    
    ## PARTIAL FACET (PERCENTILE)
    
    # Income to Expenditures - Percentile RuralUrban Facetted Comparison Graph
    pdf(paste0("../outputs/Graphs/Percentile/Income to Expenditures - Percentile RuralUrban Facetted Comparison_", country, ".pdf"), width = 15, height = 12)
    
    for (yr in unique(filtered_result_percentile$year)) {
      data_year <- filtered_result_percentile %>% filter(year == yr)
      p <- ggplot(data = data_year, mapping = aes(x = expense_centile, y = income_centile)) +
        geom_point(alpha = 0.25) +
        geom_smooth(method = "loess", color = "blue", method.args = list(control = loess.control(surface = "direct"))) +
        geom_abline(intercept = 0, slope = 1, color = "red", linetype = "dashed") +
        facet_wrap(~ rururb_HH) +
        theme_minimal() +
        guides(color = "none") +
        labs(title = paste("Reported Income Centile Compared to Reported Expenditures Centile in", country, "Households in", yr, "(FAMD)"),
             subtitle = "Data sourced from local government surveys, standardized to 2020 USD",
             x = "Household Annual Reported Expenditures (%)",
             y = "Household Annual Reported Income (%)")
      print(p)
    }
    dev.off()
    
    # Income to Asset - Percentile RuralUrban Facetted Comparison Graph
    pdf(paste0("../outputs/Graphs/Percentile/Income to Asset - Percentile RuralUrban Facetted Comparison_", country, ".pdf"), width = 15, height = 12)
    
    for (yr in unique(filtered_result_percentile$year)) {
      data_year <- filtered_result_percentile %>% filter(year == yr)
      p <- ggplot(data = data_year, mapping = aes(x = predicted_income_centile, y = income_centile)) +
        geom_point(alpha = 0.25) +
        geom_smooth(method = "loess", color = "blue", method.args = list(control = loess.control(surface = "direct"))) +
        geom_abline(intercept = 0, slope = 1, color = "red", linetype = "dashed") +
        facet_wrap(~ rururb_HH) +
        theme_minimal() +
        guides(color = "none") +
        labs(title = paste("Reported Income Centile Compared to Wealth Index (PCA)'s Predicted Income Centile in", country, "Households in", yr, "(FAMD)"),
             subtitle = "Data sourced from local government surveys, standardized to 2020 USD",
             x = "Household Annual Predicted Income (%)",
             y = "Household Annual Reported Income (%)")
      print(p)
    }
    dev.off()
    
    # Asset to Expenditures - Percentile RuralUrban Facetted Comparison Graph
    pdf(paste0("../outputs/Graphs/Percentile/Asset to Expenditures - Percentile RuralUrban Facetted Comparison_", country, ".pdf"), width = 15, height = 12)
    
    for (yr in unique(filtered_result_percentile$year)) {
      data_year <- filtered_result_percentile %>% filter(year == yr)
      p <- ggplot(data = data_year, mapping = aes(x = predicted_income_centile, y = expense_centile)) +
        geom_point(alpha = 0.25) +
        geom_smooth(method = "loess", color = "blue", method.args = list(control = loess.control(surface = "direct"))) +
        geom_abline(intercept = 0, slope = 1, color = "red", linetype = "dashed") +
        facet_wrap(~ rururb_HH) +
        theme_minimal() +
        guides(color = "none") +
        labs(title = paste("Reported Expenditures Centile Compared to Wealth Index (PCA)'s Predicted Income Centile in", country, "Households in", yr, "(FAMD)"),
             subtitle = "Data sourced from local government surveys, standardized to 2020 USD",
             x = "Household Annual Predicted Income (%)",
             y = "Household Annual Reported Expenditures (%)")
      print(p)
    }
    dev.off()
    
    ## NO FACET (PERCENTILE)
    
    # Income to Expenditures - Percentile No Facet Comparison Graph
    pdf(paste0("../outputs/Graphs/Percentile/Income to Expenditures - Percentile No Facet Comparison_", country, ".pdf"), width = 15, height = 12)
    
    for (yr in unique(filtered_result_percentile$year)) {
      data_year <- filtered_result_percentile %>% filter(year == yr)
      p <- ggplot(data = data_year, mapping = aes(x = expense_centile, y = income_centile)) +
        geom_point(alpha = 0.25) +
        geom_smooth(method = "loess", color = "blue", method.args = list(control = loess.control(surface = "direct"))) +
        geom_abline(intercept = 0, slope = 1, color = "red", linetype = "dashed") +
        theme_minimal() +
        guides(color = "none") +
        labs(title = paste("Reported Income Centile Compared to Reported Expenditures Centile in", country, "Households in", yr, "(FAMD)"),
             subtitle = "Data sourced from local government surveys, standardized to 2020 USD",
             x = "Household Annual Reported Expenditures (%)",
             y = "Household Annual Reported Income (%)")
      print(p)
    }
    dev.off()
    
    # Income to Asset - Percentile No Facet Comparison Graph
    pdf(paste0("../outputs/Graphs/Percentile/Income to Asset - Percentile No Facet Comparison_", country, ".pdf"), width = 15, height = 12)
    
    for (yr in unique(filtered_result_percentile$year)) {
      data_year <- filtered_result_percentile %>% filter(year == yr)
      p <- ggplot(data = data_year, mapping = aes(x = predicted_income_centile, y = income_centile)) +
        geom_point(alpha = 0.25) +
        geom_smooth(method = "loess", color = "blue", method.args = list(control = loess.control(surface = "direct"))) +
        geom_abline(intercept = 0, slope = 1, color = "red", linetype = "dashed") +
        theme_minimal() +
        guides(color = "none") +
        labs(title = paste("Reported Income Centile Compared to Wealth Index (PCA)'s Predicted Income Centile in", country, "Households in", yr, "(FAMD)"),
             subtitle = "Data sourced from local government surveys, standardized to 2020 USD",
             x = "Household Annual Predicted Income (%)",
             y = "Household Annual Reported Income (%)")
      print(p)
    }
    dev.off()
    
    # Asset to Expenditures - Percentile No Facet Comparison Graph
    pdf(paste0("../outputs/Graphs/Percentile/Asset to Expenditures - Percentile No Facet Comparison_", country, ".pdf"), width = 15, height = 12)
    
    for (yr in unique(filtered_result_percentile$year)) {
      data_year <- filtered_result_percentile %>% filter(year == yr)
      p <- ggplot(data = data_year, mapping = aes(x = predicted_income_centile, y = expense_centile)) +
        geom_point(alpha = 0.25) +
        geom_smooth(method = "loess", color = "blue", method.args = list(control = loess.control(surface = "direct"))) +
        geom_abline(intercept = 0, slope = 1, color = "red", linetype = "dashed") +
        theme_minimal() +
        guides(color = "none") +
        labs(title = paste("Reported Expenditures Centile Compared to Wealth Index (PCA)'s Predicted Income Centile in", country, "Households in", yr, "(FAMD)"),
             subtitle = "Data sourced from local government surveys, standardized to 2020 USD",
             x = "Household Annual Predicted Income (%)",
             y = "Household Annual Reported Expenditures (%)")
      print(p)
    }
    dev.off()
    
    
    
    ## MONEY GRAPHS ##
    
    ## FULLY FACETTED (MONEY)
    
    # Income to Expenditures - Money Fully Facetted Comparison Graph
    pdf(paste0("../outputs/Graphs/Money/Income to Expenditures - Money Fully Facetted Comparison_", country, ".pdf"), width = 15, height = 12)
    
    for (yr in unique(filtered_result$year)) {
      data_year <- filtered_result %>% filter(year == yr)
      p <- ggplot(data = data_year, mapping = aes(x = totexp_HH, y = totdinc_HH)) +
        geom_point(alpha = 0.25) +
        geom_smooth(method = "loess", color = "blue", method.args = list(control = loess.control(surface = "direct"))) +
        geom_abline(intercept = 0, slope = 1, color = "red", linetype = "dashed") +
        scale_x_continuous(limits = c(0,max(filtered_result$totexp_HH, filtered_result$totdinc_HH))) +
        scale_y_continuous(limits = c(0,max(filtered_result$totexp_HH, filtered_result$totdinc_HH))) +
        facet_wrap(~ reg_HH + rururb_HH) +
        theme_minimal() +
        guides(color = "none") +
        labs(title = paste("Reported Income Compared to Reported Expenditures in", country, "Households in", yr, "(FAMD)"),
             subtitle = "Data sourced from local government surveys, standardized to 2020 USD",
             x = "Household Annual Reported Expenditures (USD)",
             y = "Household Annual Reported Income (USD)")
      print(p)
    }
    dev.off()
    
    # Income to Asset - Money Fully Facetted Comparison Graph
    pdf(paste0("../outputs/Graphs/Money/Income to Asset - Money Fully Facetted Comparison_", country, ".pdf"), width = 15, height = 12)
    
    for (yr in unique(filtered_result$year)) {
      data_year <- filtered_result %>% filter(year == yr)
      p <- ggplot(data = data_year, mapping = aes(x = predicted_income_HH, y = totdinc_HH)) +
        geom_point(alpha = 0.25) +
        geom_smooth(method = "loess", color = "blue", method.args = list(control = loess.control(surface = "direct"))) +
        geom_abline(intercept = 0, slope = 1, color = "red", linetype = "dashed") +
        scale_x_continuous(limits = c(0,max(filtered_result$predicted_income_HH, filtered_result$totdinc_HH))) +
        scale_y_continuous(limits = c(0,max(filtered_result$predicted_income_HH, filtered_result$totdinc_HH))) +
        facet_wrap(~ reg_HH + rururb_HH) +
        theme_minimal() +
        guides(color = "none") +
        labs(title = paste("Reported Income Compared to Wealth Index (PCA)'s Predicted Income in", country, "Households in", yr, "(FAMD)"),
             subtitle = "Data sourced from local government surveys, standardized to 2020 USD",
             x = "Household PCA Wealth Score Asset Based Predicted Income (USD)",
             y = "Household Annual Reported Income (USD)")
      print(p)
    }
    dev.off()
    
    
    # Asset to Expenditures - Money Fully Facetted Comparison Graph
    pdf(paste0("../outputs/Graphs/Money/Asset to Expenditures - Money Fully Facetted Comparison_", country, ".pdf"), width = 15, height = 12)
    
    for (yr in unique(filtered_result$year)) {
      data_year <- filtered_result %>% filter(year == yr)
      p <- ggplot(data = data_year, mapping = aes(x = predicted_income_HH, y = totexp_HH)) +
        geom_point(alpha = 0.25) +
        geom_smooth(method = "loess", color = "blue", method.args = list(control = loess.control(surface = "direct"))) +
        geom_abline(intercept = 0, slope = 1, color = "red", linetype = "dashed") +
        scale_x_continuous(limits = c(0,max(filtered_result$predicted_income_HH, filtered_result$totexp_HH))) +
        scale_y_continuous(limits = c(0,max(filtered_result$predicted_income_HH, filtered_result$totexp_HH))) +
        facet_wrap(~ reg_HH + rururb_HH) +
        theme_minimal() +
        guides(color = "none") +
        labs(title = paste("Reported Expenditures Compared to Wealth Index (PCA)'s Predicted Income in", country, "Households in", yr, "(FAMD)"),
             subtitle = "Data sourced from local government surveys, standardized to 2020 USD",
             x = "Household PCA Wealth Score Asset Based Predicted Income (USD)",
             y = "Household Annual Reported Expenditures (USD)")
      print(p)
    }
    dev.off()
    
    ## PARTIAL FACET (MONEY)
    
    # Income to Expenditures - Money RuralUrban Facetted Comparison Graph
    pdf(paste0("../outputs/Graphs/Money/Income to Expenditures - Money RuralUrban Facetted Comparison_", country, ".pdf"), width = 15, height = 12)
    
    for (yr in unique(filtered_result$year)) {
      data_year <- filtered_result %>% filter(year == yr)
      p <- ggplot(data = data_year, mapping = aes(x = totexp_HH, y = totdinc_HH)) +
        geom_point(alpha = 0.25) +
        geom_smooth(method = "loess", color = "blue", method.args = list(control = loess.control(surface = "direct"))) +
        geom_abline(intercept = 0, slope = 1, color = "red", linetype = "dashed") +
        scale_x_continuous(limits = c(0,max(filtered_result$totexp_HH, filtered_result$totdinc_HH))) +
        scale_y_continuous(limits = c(0,max(filtered_result$totexp_HH, filtered_result$totdinc_HH))) +
        facet_wrap(~ rururb_HH) +
        theme_minimal() +
        guides(color = "none") +
        labs(title = paste("Reported Income Compared to Reported Expenditures in", country, "Households in", yr, "(FAMD)"),
             subtitle = "Data sourced from local government surveys, standardized to 2020 USD",
             x = "Household Annual Reported Expenditures (USD)",
             y = "Household Annual Reported Income (USD)")
      print(p)
    }
    dev.off()
    
    # Income to Asset - Money RuralUrban Facetted Comparison Graph
    pdf(paste0("../outputs/Graphs/Money/Income to Asset - Money RuralUrban Facetted Comparison_", country, ".pdf"), width = 15, height = 12)
    
    for (yr in unique(filtered_result$year)) {
      data_year <- filtered_result %>% filter(year == yr)
      p <- ggplot(data = data_year, mapping = aes(x = predicted_income_HH, y = totdinc_HH)) +
        geom_point(alpha = 0.25) +
        geom_smooth(method = "loess", color = "blue", method.args = list(control = loess.control(surface = "direct"))) +
        geom_abline(intercept = 0, slope = 1, color = "red", linetype = "dashed") +
        scale_x_continuous(limits = c(0,max(filtered_result$predicted_income_HH, filtered_result$totdinc_HH))) +
        scale_y_continuous(limits = c(0,max(filtered_result$predicted_income_HH, filtered_result$totdinc_HH))) +
        facet_wrap(~ rururb_HH) +
        theme_minimal() +
        guides(color = "none") +
        labs(title = paste("Reported Income Compared to Wealth Index (PCA)'s Predicted Income in", country, "Households in", yr, "(FAMD)"),
             subtitle = "Data sourced from local government surveys, standardized to 2020 USD",
             x = "Household PCA Wealth Score Asset Based Predicted Income (USD)",
             y = "Household Annual Reported Income (USD)")
      print(p)
    }
    dev.off()
    
    
    # Asset to Expenditures - Money RuralUrban Facetted Comparison Graph
    pdf(paste0("../outputs/Graphs/Money/Asset to Expenditures - Money RuralUrban Facetted Comparison_", country, ".pdf"), width = 15, height = 12)
    
    for (yr in unique(filtered_result$year)) {
      data_year <- filtered_result %>% filter(year == yr)
      p <- ggplot(data = data_year, mapping = aes(x = predicted_income_HH, y = totexp_HH)) +
        geom_point(alpha = 0.25) +
        geom_smooth(method = "loess", color = "blue", method.args = list(control = loess.control(surface = "direct"))) +
        geom_abline(intercept = 0, slope = 1, color = "red", linetype = "dashed") +
        scale_x_continuous(limits = c(0,max(filtered_result$predicted_income_HH, filtered_result$totexp_HH))) +
        scale_y_continuous(limits = c(0,max(filtered_result$predicted_income_HH, filtered_result$totexp_HH))) +
        facet_wrap(~ rururb_HH) +
        theme_minimal() +
        guides(color = "none") +
        labs(title = paste("Reported Expenditures Compared to Wealth Index (PCA)'s Predicted Income in", country, "Households in", yr, "(FAMD)"),
             subtitle = "Data sourced from local government surveys, standardized to 2020 USD",
             x = "Household PCA Wealth Score Asset Based Predicted Income (USD)",
             y = "Household Annual Reported Expenditures (USD)")
      print(p)
    }
    dev.off()
    
    
    ## NO FACET (MONEY)
    
    # Income to Expenditures - Money No Facet Comparison Graph
    pdf(paste0("../outputs/Graphs/Money/Income to Expenditures - Money No Facet Comparison_", country, ".pdf"), width = 12, height = 9)
    
    for (yr in unique(filtered_result$year)) {
      data_year <- filtered_result %>% filter(year == yr)
      p <- ggplot(data = data_year, mapping = aes(x = totexp_HH, y = totdinc_HH)) +
        geom_point(alpha = 0.25) +
        geom_smooth(method = "loess", color = "blue", method.args = list(control = loess.control(surface = "direct"))) +
        geom_abline(intercept = 0, slope = 1, color = "red", linetype = "dashed") +
        scale_x_continuous(limits = c(0,max(filtered_result$totexp_HH, filtered_result$totdinc_HH))) +
        scale_y_continuous(limits = c(0,max(filtered_result$totexp_HH, filtered_result$totdinc_HH))) +
        labs(title = paste("Reported Income Compared to Reported Expenditures in", country, "Households in", yr, "(FAMD)"),
             subtitle = "Data sourced from local government surveys, standardized to 2020 USD",
             x = "Household Annual Reported Expenditures (USD)",
             y = "Household Annual Reported Income (USD)") +
        theme_minimal()
      print(p)
    }
    dev.off()
    
    # Income to Asset - Money No Facet Comparison Graph
    pdf(paste0("../outputs/Graphs/Money/Income to Asset - Money No Facet Comparison_", country, ".pdf"), width = 12, height = 9)
    
    for (yr in unique(filtered_result$year)) {
      data_year <- filtered_result %>% filter(year == yr)
      p <- ggplot(data = data_year, mapping = aes(x = predicted_income_HH, y = totdinc_HH)) +
        geom_point(alpha = 0.25) +
        facet_wrap(~ year) +
        geom_smooth(method = "loess", color = "blue", method.args = list(control = loess.control(surface = "direct"))) +
        geom_abline(intercept = 0, slope = 1, color = "red", linetype = "dashed") +
        scale_x_continuous(limits = c(0,max(filtered_result$predicted_income_HH, filtered_result$totdinc_HH))) +
        scale_y_continuous(limits = c(0,max(filtered_result$predicted_income_HH, filtered_result$totdinc_HH))) +
        labs(title = paste("Reported Income Compared to Wealth Index (PCA)'s Predicted Income in", country, "Households", "(FAMD)"),
             subtitle = "Data sourced from local government surveys, standardized to 2020 USD",
             x = "Household PCA Wealth Score Asset Based Predicted Income (USD)",
             y = "Household Annual Reported Income (USD)") +
        theme_minimal()
      print(p)
    }
    dev.off()
    
    
    # Expenditures to Asset - Money No Facet Comparison Graph
    pdf(paste0("../outputs/Graphs/Money/Expenditures to Asset - Money No Facet Comparison_", country, ".pdf"), width = 12, height = 9)
    
    for (yr in unique(filtered_result$year)) {
      data_year <- filtered_result %>% filter(year == yr)
      p <- ggplot(data = data_year, mapping = aes(x = predicted_income_HH, y = totexp_HH)) +
        geom_point(alpha = 0.25) +
        facet_wrap(~ year) +
        geom_smooth(method = "loess", color = "blue", method.args = list(control = loess.control(surface = "direct"))) +
        geom_abline(intercept = 0, slope = 1, color = "red", linetype = "dashed") +
        scale_x_continuous(limits = c(0,max(filtered_result$predicted_income_HH, filtered_result$totexp_HH))) +
        scale_y_continuous(limits = c(0,max(filtered_result$predicted_income_HH, filtered_result$totexp_HH))) +
        labs(title = paste("Reported Expenditures Compared to Wealth Index (PCA)'s Predicted Income in", country, "Households", "(FAMD)"),
             subtitle = "Data sourced from local government surveys, standardized to 2020 USD",
             x = "Household PCA Wealth Score Asset Based Predicted Income (USD)",
             y = "Household Annual Reported Expenditures (USD)") +
        theme_minimal()
      print(p)
    }
    dev.off()
    
  })
  
}

print("Finished processing visualizations for graphs...")
