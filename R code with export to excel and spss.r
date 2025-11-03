library(foreign)    # For SPSS export
library(dplyr)      # Data manipulation
library(ggplot2)    # Visualization
library(lubridate)  # Date handling
library(writexl)    # Export to Excel

cat("Libraries loaded successfully.\n")
data <- read.csv("D:/Users/THINKPAD/Downloads/project 1 from sql.csv",
                 header = TRUE, stringsAsFactors = FALSE)
cat("Data imported successfully. Rows:", nrow(data), "Columns:", ncol(data), "\n")


data$order_date <- as.Date(data$order_date, format = "%m/%d/%Y")
cat("Date column converted to Date type.\n")

# Basic KPIs
total_revenue <- sum(data$net_revenue, na.rm = TRUE)
total_orders  <- length(unique(data$order_id))
avg_order_val <- total_revenue / total_orders

cat("\n--- KPIs ---\n")
cat("Total Revenue:", total_revenue, "\n")
cat("Total Orders:", total_orders, "\n")
cat("Average Order Value:", round(avg_order_val, 2), "\n")

# Monthly Revenue Summary

monthly_summary <- data %>%
  mutate(month = floor_date(order_date, "month")) %>%
  group_by(month) %>%
  summarise(revenue = sum(net_revenue, na.rm = TRUE),
            orders = n_distinct(order_id))

cat("\n--- Monthly Summary (first 5 rows) ---\n")
print(head(monthly_summary))


# Visualization
cat("\nCreating charts...\n")

# Monthly revenue trend
ggplot(monthly_summary, aes(x = month, y = revenue)) +
  geom_line(color = "blue", size = 1) +
  labs(title = "Monthly Revenue Trend", x = "Month", y = "Revenue")

# Revenue by product category
category_summary <- data %>%
  group_by(product_category) %>%
  summarise(revenue = sum(net_revenue, na.rm = TRUE)) %>%
  arrange(desc(revenue))

ggplot(category_summary, aes(x = reorder(product_category, revenue), y = revenue)) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  labs(title = "Revenue by Product Category", x = "Category", y = "Revenue")

cat("Charts created (view in RStudio Plots pane).\n")


# Export results
excel_path <- "D:/Users/THINKPAD/Downloads/analysis_results.xlsx"
write_xlsx(list(Monthly = monthly_summary,
                Category = category_summary),
           excel_path)

# SPSS export (.txt + .sps)
txt_path <- "D:/Users/THINKPAD/Downloads/data_for_spss.txt"
sps_path <- "D:/Users/THINKPAD/Downloads/import_in_spss.sps"
write.foreign(data, datafile = txt_path, codefile = sps_path, package = "SPSS")

cat("\n--- Export Complete ---\n")
cat("Excel file saved at:", excel_path, "\n")
cat("SPSS files saved at:\n", txt_path, "\n", sps_path, "\n")
cat("\nProject finished successfully!\n")
