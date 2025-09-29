library(gridExtra)
library(dplyr)

print("Starting visualization for tables...")

erf_processed <- read.csv("../outputs/Dataframes/erf_processed.csv")

create_percentile_pdf <- function(data, x_col, y_col, groups = 5, pdf_filename = "percentile_comparison.pdf", country) {
  
  # Split data by year
  data_by_year <- split(data, data$year)
  
  # Create PDF
  pdf(file = pdf_filename, height = 11, width = 8.5)
  
  for (year in names(data_by_year)) {
    yearly_data <- data_by_year[[year]]
    
    # Calculate Percentiles
    yearly_data <- yearly_data %>%
      mutate(
        XPercentile = ntile(!!sym(x_col), groups),
        YPercentile = ntile(!!sym(y_col), groups)
      )
    
    # Create Contingency Table
    contingency_table <- table(yearly_data$XPercentile, yearly_data$YPercentile)
    
    # Create a matrix for the contingency table with proper dimensions
    contingency_matrix <- matrix(0, nrow = groups, ncol = groups, 
                                 dimnames = list(paste0("Q", 1:groups), paste0("Q", 1:groups)))
    
    # Fill the contingency matrix
    for (i in seq_len(groups)) {
      for (j in seq_len(groups)) {
        row_name <- as.character(i)
        col_name <- as.character(j)
        if (row_name %in% rownames(contingency_table) && col_name %in% colnames(contingency_table)) {
          contingency_matrix[i, j] <- contingency_table[row_name, col_name]
        }
      }
    }
    
    # Calculate percentages
    percentage_matrix <- prop.table(contingency_matrix, 1) * 100
    
    # Replace NaN with 0 and round to two decimal places
    percentage_matrix[is.nan(percentage_matrix)] <- 0
    percentage_matrix <- round(percentage_matrix, 2)
    
    # Convert to data frame for printing
    df_contingency_table <- as.data.frame(percentage_matrix)
    df_contingency_table$Percentile <- paste0("Q", 1:groups)
    
    # Reorder columns to place Percentile on the left
    df_contingency_table <- df_contingency_table[, c("Percentile", paste0("Q", 1:groups))]
    
    # Create title for the year and axes
    title <- paste("Percentile Comparison in", country, "at", year)
    x_axis_title <- paste("X Axis: Percentiles of", x_col)
    y_axis_title <- paste("Y Axis: Percentiles of", y_col)
    
    # Create a grid layout
    grid.newpage()
    pushViewport(viewport(layout = grid.layout(4, 1, heights = unit.c(unit(0.8, "inches"), unit(0.5, "inches"), unit(0.5, "inches"), unit(7.2, "inches")))))
    
    # Add the main title
    grid.text(title, x = unit(0.5, "npc"), y = unit(0.98, "npc"),
              gp = gpar(fontsize = 16, fontface = "bold"), just = "center", vp = viewport(layout.pos.row = 1, layout.pos.col = 1))
    
    # Add the axis titles
    grid.text(x_axis_title, x = unit(0.5, "npc"), y = unit(-4, "npc"),
              gp = gpar(fontsize = 12), just = "center", vp = viewport(layout.pos.row = 2, layout.pos.col = 1))
    grid.text(y_axis_title, x = unit(0.05, "npc"), y = unit(-7, "npc"), rot = 90,
              gp = gpar(fontsize = 12), just = "center", vp = viewport(layout.pos.row = 3, layout.pos.col = 1))
    
    # Print the percentage table with Percentiles on the left
    grid.table(df_contingency_table, rows = NULL, theme = ttheme_minimal(base_size = 10), 
               vp = viewport(layout.pos.row = 4, layout.pos.col = 1))
  }
  
  # Close the PDF
  dev.off()
}

# Loop through each country and create separate tables for each country
for (country in unique(erf_processed$country)) {
  
  # Filter data by country
  country_data <- erf_processed %>% filter(country == !!country)
  
  # Income vs Predicted Income
  create_percentile_pdf(country_data, "income_centile", "predicted_income_centile", groups = 2, 
                        pdf_filename = paste0("../outputs/Tables/Income to Asset Percentile Table - 2x2_", country, ".pdf"), country)
  create_percentile_pdf(country_data, "income_centile", "predicted_income_centile", groups = 5, 
                        pdf_filename = paste0("../outputs/Tables/Income to Asset Percentile Table - 5x5_", country, ".pdf"), country)
  create_percentile_pdf(country_data, "income_centile", "predicted_income_centile", groups = 10, 
                        pdf_filename = paste0("../outputs/Tables/Income to Asset Percentile Table - 10x10_", country, ".pdf"), country)
  
  # Income vs Expenditure
  create_percentile_pdf(country_data, "income_centile", "expense_centile", groups = 2, 
                        pdf_filename = paste0("../outputs/Tables/Income to Expense Percentile Table - 2x2_", country, ".pdf"), country)
  create_percentile_pdf(country_data, "income_centile", "expense_centile", groups = 5, 
                        pdf_filename = paste0("../outputs/Tables/Income to Expense Percentile Table - 5x5_", country, ".pdf"), country)
  create_percentile_pdf(country_data, "income_centile", "expense_centile", groups = 10, 
                        pdf_filename = paste0("../outputs/Tables/Income to Expense Percentile Table - 10x10_", country, ".pdf"), country)
  
  # Expenditure vs Predicted Income
  create_percentile_pdf(country_data, "expense_centile", "predicted_income_centile", groups = 2, 
                        pdf_filename = paste0("../outputs/Tables/Expense to Asset Percentile Table - 2x2_", country, ".pdf"), country)
  create_percentile_pdf(country_data, "expense_centile", "predicted_income_centile", groups = 5, 
                        pdf_filename = paste0("../outputs/Tables/Expense to Asset Percentile Table - 5x5_", country, ".pdf"), country)
  create_percentile_pdf(country_data, "expense_centile", "predicted_income_centile", groups = 10, 
                        pdf_filename = paste0("../outputs/Tables/Expense to Asset Percentile Table - 10x10_", country, ".pdf"), country)
}

print("Visualization for tables complete")
