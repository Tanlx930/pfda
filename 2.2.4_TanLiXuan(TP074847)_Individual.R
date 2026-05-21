rm(list = ls())
gc()

# STEP 1: LOAD REQUIRED LIBRARIES
cat("\n=== Loading Required Libraries ===\n")
required_packages <- c("dplyr", "ggplot2", "scales", "RColorBrewer", "tidyr")
new_packages <- required_packages[!(required_packages %in% installed.packages()[,"Package"])]
if(length(new_packages)) install.packages(new_packages)
library(dplyr)
library(ggplot2)
library(scales)
library(RColorBrewer)
library(tidyr)

# STEP 2: LOAD AND PREPARE DATA
cat("\n=== Loading Dataset ===\n")
setwd("W:/TLX/APU/SEM 1/PFDA/Assignment")
data <- read.csv("Dataset/HackingData_Cleaned.csv", stringsAsFactors = FALSE)
cat(paste0("✓ Dataset loaded: ", nrow(data), " rows, ", ncol(data), " columns\n"))
data$Date <- as.Date(data$Date)
data$Ransom <- as.numeric(data$Ransom)
data$Loss <- as.numeric(data$Loss)
data$DownTime <- as.numeric(data$DownTime)
data <- data %>%
  filter(!is.na(Country), !is.na(Loss), !is.na(DownTime), !is.na(WebServer))
cat(paste0("✓ Data prepared: ", nrow(data), " complete records\n"))
str(data)
if(!dir.exists("Final_Graph/OBJ 1")) {
  dir.create("Final_Graph/OBJ 1", recursive = TRUE)
}
if(!dir.exists("Final_Graph/OBJ 2")) {
  dir.create("Final_Graph/OBJ 2", recursive = TRUE)
}
if(!dir.exists("Final_Graph/OBJ 3")) {
  dir.create("Final_Graph/OBJ 3", recursive = TRUE)
}

# OBJECTIVE 1: COUNTRIES WITH HIGHEST NUMBER OF DEFACED WEBSITES
cat("OBJECTIVE 1: COUNTRY-BASED DEFACEMENT ANALYSIS\n")
country_incidents <- data %>%
  group_by(Country) %>%
  summarise(
    Incident_Count = n(),
    .groups = 'drop'
  ) %>%
  arrange(desc(Incident_Count))
cat("\nTop 10 Countries by Incident Count:\n")
print(head(country_incidents, 10))
#-------------------------------------------------------------------------------
# GRAPH 1_1: Bar chart of top 15 countries
#-------------------------------------------------------------------------------
cat("\n--- Generating 1_1: Top Countries Bar Chart ---\n")
plot_1_1 <- ggplot(head(country_incidents, 15), 
                    aes(x = reorder(Country, Incident_Count), y = Incident_Count)) +
  geom_bar(stat = "identity", fill = "#E74C3C", alpha = 0.8) +
  geom_text(aes(label = Incident_Count), hjust = -0.2, size = 3.5) +
  coord_flip() +
  labs(
    title = "Top 15 Countries by Defacement Incidents",
    subtitle = paste0("Total incidents analyzed: ", nrow(data)),
    x = "Country",
    y = "Number of Incidents"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    axis.text = element_text(size = 10)
  )
ggsave("Final_Graph/OBJ 1/1_1_Top_Countries_Bar.png", plot_1_1, 
       width = 10, height = 8, dpi = 300)
print(plot_1_1)
cat("✓ Graph saved: 1_1_Top_Countries_Bar.png\n")
#-------------------------------------------------------------------------------
# GRAPH 1_2: Cumulative percentage bar chart
#-------------------------------------------------------------------------------
cat("\n--- Generating 1_2: Cumulative Percentage Chart ---\n")
country_incidents_cumsum <- country_incidents %>%
  mutate(
    Percentage = (Incident_Count / sum(Incident_Count)) * 100,
    Cumulative_Percentage = cumsum(Percentage)
  )
plot_1_2 <- ggplot(head(country_incidents_cumsum, 15), 
                    aes(x = reorder(Country, -Incident_Count))) +
  geom_bar(aes(y = Percentage), stat = "identity", fill = "#3498DB", alpha = 0.7) +
  geom_line(aes(y = Cumulative_Percentage, group = 1), color = "#E74C3C", size = 1.5) +
  geom_point(aes(y = Cumulative_Percentage), color = "#E74C3C", size = 3) +
  geom_hline(yintercept = 50, linetype = "dashed", color = "gray50") +
  geom_hline(yintercept = 80, linetype = "dashed", color = "gray50") +
  labs(
    title = "Cumulative Percentage of Incidents by Country",
    subtitle = "Bar: Individual % | Line: Cumulative %",
    x = "Country",
    y = "Percentage (%)"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    axis.text.x = element_text(angle = 45, hjust = 1)
  )
ggsave("Final_Graph/OBJ 1/1_2_Cumulative_Percentage.png", plot_1_2, 
       width = 12, height = 8, dpi = 300)
print(plot_1_2)
cat("✓ Graph saved: 1_2_Cumulative_Percentage.png\n")
#-------------------------------------------------------------------------------
# GRAPH 1_3: Lorenz curve (inequality visualization)
#-------------------------------------------------------------------------------
cat("\n--- Generating 1_3: Lorenz Curve ---\n")
gini_coefficient <- function(x) {
  x <- sort(x)
  n <- length(x)
  2 * sum((1:n) * x) / (n * sum(x)) - (n + 1) / n
}
gini_value <- gini_coefficient(country_incidents$Incident_Count)
cat(paste0("Gini Coefficient: ", round(gini_value, 4), "\n"))
lorenz_data <- country_incidents %>%
  arrange(Incident_Count) %>%
  mutate(
    Cumulative_Pop = cumsum(rep(1, n())) / n() * 100,
    Cumulative_Incidents = cumsum(Incident_Count) / sum(Incident_Count) * 100
  )
plot_1_3a <- ggplot(lorenz_data, aes(x = Cumulative_Pop, y = Cumulative_Incidents)) +
  geom_line(color = "#E74C3C", size = 1.5) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "gray50") +
  geom_ribbon(aes(ymin = Cumulative_Pop, ymax = Cumulative_Incidents), 
              fill = "#E74C3C", alpha = 0.2) +
  labs(
    title = "Lorenz Curve: Distribution of Defacement Incidents Across Countries",
    subtitle = paste0("Gini Coefficient: ", round(gini_value, 4), " (Higher = More Unequal)"),
    x = "Cumulative % of Countries",
    y = "Cumulative % of Incidents"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 14)
  )
ggsave("Final_Graph/OBJ 1/1_3_Lorenz_Curve.png", plot_1_3a, 
       width = 10, height = 8, dpi = 300)
print(plot_1_3a)
cat("✓ Graph saved: 1_3_Lorenz_Curve.png\n")
#-------------------------------------------------------------------------------
# GRAPH 1_4: Regional incident distribution
#-------------------------------------------------------------------------------
cat("\n--- Generating 1_4: Regional Distribution ---\n")
region_mapping <- data.frame(
  Country = unique(data$Country),
  stringsAsFactors = FALSE
) %>%
  mutate(
    Region = case_when(
      Country %in% c("USA", "United States", "US", "Canada", "Mexico") ~ "North America",
      Country %in% c("Brazil", "Argentina", "Chile", "Colombia", "Peru") ~ "South America",
      Country %in% c("China", "Japan", "India", "Singapore", "Indonesia", 
                     "Malaysia", "Thailand", "Vietnam", "Philippines", "Korea",
                     "South Korea", "Taiwan", "Pakistan", "Bangladesh") ~ "Asia",
      Country %in% c("UK", "United Kingdom", "Germany", "France", "Italy", "Spain", 
                     "Netherlands", "Poland", "Russia", "Ukraine", "Romania",
                     "Sweden", "Norway", "Belgium", "Austria", "Switzerland") ~ "Europe",
      Country %in% c("Australia", "New Zealand") ~ "Oceania",
      Country %in% c("South Africa", "Nigeria", "Egypt", "Kenya", "Morocco") ~ "Africa",
      TRUE ~ "Other/Unknown"
    )
  )
regional_data <- data %>%
  left_join(region_mapping, by = "Country") %>%
  group_by(Region) %>%
  summarise(
    Incident_Count = n(),
    .groups = 'drop'
  ) %>%
  arrange(desc(Incident_Count))
cat("\nIncidents by Region:\n")
print(regional_data)
plot_1_4a <- ggplot(regional_data, aes(x = reorder(Region, Incident_Count), 
                                        y = Incident_Count, fill = Region)) +
  geom_bar(stat = "identity", alpha = 0.8) +
  geom_text(aes(label = Incident_Count), hjust = -0.2, size = 4) +
  coord_flip() +
  scale_fill_brewer(palette = "Set3") +
  labs(
    title = "Defacement Incidents by Geographic Region",
    subtitle = paste0("Total regions analyzed: ", nrow(regional_data)),
    x = "Region",
    y = "Number of Incidents"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    legend.position = "none"
  )
ggsave("Final_Graph/OBJ 1/1_4_Regional_Distribution.png", plot_1_4a, 
       width = 10, height = 8, dpi = 300)
print(plot_1_4a)
cat("✓ Graph saved: 1_4_Regional_Distribution.png\n")

# OBJECTIVE 2: CORRELATION BETWEEN DOWNTIME AND FINANCIAL LOSS
cat("OBJECTIVE 2: DOWNTIME VS FINANCIAL LOSS CORRELATION ANALYSIS\n")
correlation <- cor(data$DownTime, data$Loss, method = "pearson")
cor_test <- cor.test(data$DownTime, data$Loss)
cat(paste0("\nPearson Correlation: ", round(correlation, 4), "\n"))
cat(paste0("P-value: ", format.pval(cor_test$p.value), "\n"))
#-------------------------------------------------------------------------------
# GRAPH 2_1: Scatter Plot with Regression Line (Downtime vs Loss)
#-------------------------------------------------------------------------------
cat("\n--- Generating 2_1: Downtime vs Loss Correlation ---\n")
graph2_1 <- ggplot(data, aes(x = DownTime, y = Loss)) +
  geom_point(alpha = 0.4, color = "#3498DB", size = 2.5) +
  geom_smooth(method = "lm", color = "#E74C3C", size = 1.5, se = TRUE, alpha = 0.2) +
  annotate("text", x = max(data$DownTime) * 0.7, y = max(data$Loss) * 0.95,
           label = paste0("r = ", round(correlation, 3), "\np < 0.001"),
           size = 6, color = "#E74C3C", fontface = "bold",
           hjust = 0.5) +
  labs(
    title = "Correlation: Downtime Duration vs Financial Loss",
    x = "Downtime Duration (hours)",
    y = "Financial Loss ($)"
  ) +
  scale_y_continuous(labels = comma) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 16, hjust = 0.5),
    panel.grid.minor = element_blank()
  )
ggsave("Final_Graph/OBJ 2/2_1_Downtime_Loss_Correlation.png", graph2_1, 
       width = 10, height = 6, dpi = 300)
print(graph2_1)
cat("✓ Graph saved: 2_1_Downtime_Loss_Correlation.png\n")
#-------------------------------------------------------------------------------
  # GRAPH 2_2: Average Loss by Downtime Category
#-------------------------------------------------------------------------------
cat("\n--- Generating 2_2: Loss by Downtime Category ---\n")
data_categorized <- data %>%
  mutate(
    DownTime_Category = case_when(
      DownTime <= 24 ~ "Short\n(≤24h)",
      DownTime <= 72 ~ "Medium\n(24-72h)",
      DownTime <= 168 ~ "Long\n(72-168h)",
      TRUE ~ "Very Long\n(>168h)"
    ),
    DownTime_Category = factor(DownTime_Category, 
                               levels = c("Short\n(≤24h)", "Medium\n(24-72h)", 
                                         "Long\n(72-168h)", "Very Long\n(>168h)"))
  )
category_summary <- data_categorized %>%
  group_by(DownTime_Category) %>%
  summarise(
    Count = n(),
    Avg_Loss = mean(Loss),
    .groups = 'drop'
  )
graph2_2 <- ggplot(category_summary, aes(x = DownTime_Category, y = Avg_Loss, fill = DownTime_Category)) +
  geom_bar(stat = "identity", alpha = 0.8, width = 0.7) +
  geom_text(aes(label = paste0("$", comma(round(Avg_Loss)))), 
            vjust = -0.5, size = 4.5, fontface = "bold") +
  scale_fill_brewer(palette = "RdYlGn", direction = -1) +
  labs(
    title = "Average Financial Loss by Downtime Duration Category",
    x = "Downtime Category",
    y = "Average Financial Loss ($)"
  ) +
  scale_y_continuous(labels = comma, limits = c(0, max(category_summary$Avg_Loss) * 1.15)) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 16, hjust = 0.5),
    axis.text.x = element_text(size = 11),
    legend.position = "none",
    panel.grid.minor = element_blank()
  )
ggsave("Final_Graph/OBJ 2/2_2_Loss_By_Category.png", graph2_2,
       width = 10, height = 6, dpi = 300)
print(graph2_2)
cat("✓ Graph saved: 2_2_Loss_By_Category.png\n")
#-------------------------------------------------------------------------------
# GRAPH 2_3: Box plot by downtime category
#-------------------------------------------------------------------------------
cat("\n--- Generating 2_3: Loss by Category Boxplot ---\n")
data_categorized_v2 <- data %>%
  mutate(
    DownTime_Category = case_when(
      DownTime <= 24 ~ "Short (≤24h)",
      DownTime <= 72 ~ "Medium (24-72h)",
      DownTime <= 168 ~ "Long (72-168h)",
      TRUE ~ "Very Long (>168h)"
    ),
    DownTime_Category = factor(DownTime_Category, 
                               levels = c("Short (≤24h)", "Medium (24-72h)", 
                                         "Long (72-168h)", "Very Long (>168h)"))
  )
plot_2_3a <- ggplot(data_categorized_v2, aes(x = DownTime_Category, y = Loss, fill = DownTime_Category)) +
  geom_boxplot(alpha = 0.7, outlier.color = "#E74C3C") +
  scale_fill_brewer(palette = "RdYlGn", direction = -1) +
  labs(
    title = "Financial Loss Distribution by Downtime Duration Category",
    subtitle = "Box plots show median, quartiles, and outliers",
    x = "Downtime Category",
    y = "Financial Loss ($)"
  ) +
  scale_y_continuous(labels = comma) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    axis.text.x = element_text(angle = 20, hjust = 1),
    legend.position = "none"
  )
ggsave("Final_Graph/OBJ 2/Q2_3A_Loss_By_Category_Boxplot.png", plot_2_3a, 
       width = 10, height = 8, dpi = 300)
print(plot_2_3a)
cat("✓ Graph saved: 2_3_Loss_By_Category_Boxplot.png\n")
#-------------------------------------------------------------------------------
# GRAPH 2_4: Actual vs Predicted
#-------------------------------------------------------------------------------
cat("\n--- Generating 2_4: Actual vs Predicted ---\n")
model <- lm(Loss ~ DownTime, data = data)
summary_model <- summary(model)
r_squared <- summary_model$r.squared
rmse <- sqrt(mean(summary_model$residuals^2))
cat(paste0("R-squared: ", round(r_squared, 4), "\n"))
cat(paste0("RMSE: $", comma(round(rmse, 2)), "\n"))
data_with_predictions <- data %>%
  mutate(Predicted_Loss = predict(model, newdata = data))
plot_2_4 <- ggplot(data_with_predictions, aes(x = Predicted_Loss, y = Loss)) +
  geom_point(alpha = 0.5, color = "#3498DB", size = 2) +
  geom_abline(slope = 1, intercept = 0, color = "#E74C3C", linetype = "dashed", size = 1) +
  annotate("text", x = max(data_with_predictions$Predicted_Loss) * 0.2, 
           y = max(data_with_predictions$Loss) * 0.9,
           label = paste0("R² = ", round(r_squared, 3), "\nRMSE = $", comma(round(rmse))),
           size = 5, color = "#E74C3C", fontface = "bold") +
  labs(
    title = "Actual vs Predicted Financial Loss",
    subtitle = "Linear model: Loss ~ Downtime | Dashed line = perfect prediction",
    x = "Predicted Loss ($)",
    y = "Actual Loss ($)"
  ) +
  scale_x_continuous(labels = comma) +
  scale_y_continuous(labels = comma) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 14)
  )
ggsave("Final_Graph/OBJ 2/2_4_Actual_vs_Predicted.png", plot_2_4, 
       width = 10, height = 8, dpi = 300)
print(plot_2_4)
cat("✓ Graph saved: 2_4_Actual_vs_Predicted.png\n")

# OBJECTIVE 3: WEB SERVER VERSIONS AND ATTACK IMPACT
cat("OBJECTIVE 3: WEB SERVER VERSIONS VS DOWNTIME/LOSS ANALYSIS\n")
server_stats <- data %>%
  group_by(WebServer) %>%
  summarise(
    Count = n(),
    Avg_DownTime = mean(DownTime),
    Avg_Loss = mean(Loss),
    Total_Loss = sum(Loss),
    .groups = 'drop'
  ) %>%
  arrange(desc(Count))
#-------------------------------------------------------------------------------
# GRAPH 3_1: Server Version Frequency
#-------------------------------------------------------------------------------
cat("\n--- Generating 3_1: Server Frequency ---\n")
graph3_1 <- ggplot(head(server_stats, 10), 
                 aes(x = reorder(WebServer, Count), y = Count)) +
  geom_bar(stat = "identity", fill = "#9B59B6", alpha = 0.8, width = 0.7) +
  geom_text(aes(label = Count), hjust = -0.3, size = 4, fontface = "bold") +
  coord_flip() +
  labs(
    title = "Top 10 Most Targeted Web Server Versions",
    x = "Web Server Version",
    y = "Number of Incidents"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 16, hjust = 0.5),
    axis.text = element_text(size = 11),
    panel.grid.minor = element_blank()
  )
ggsave("Final_Graph/OBJ 3/01_Server_Frequency.png", graph3_1, 
       width = 10, height = 6, dpi = 300)
print(graph3_1)
cat("✓ Graph saved: 01_Server_Frequency.png\n")
#-------------------------------------------------------------------------------
# GRAPH 3_2: Average Downtime by Server
#-------------------------------------------------------------------------------
cat("\n--- Generating 3_2: Average Downtime by Server ---\n")
graph3_2 <- ggplot(head(server_stats, 10), 
                  aes(x = reorder(WebServer, Avg_DownTime), y = Avg_DownTime)) +
  geom_bar(stat = "identity", fill = "#E67E22", alpha = 0.8, width = 0.7) +
  geom_text(aes(label = round(Avg_DownTime, 1)), hjust = -0.3, size = 4, fontface = "bold") +
  coord_flip() +
  labs(
    title = "Average Downtime by Web Server Version (Top 10)",
    x = "Web Server Version",
    y = "Average Downtime (hours)"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 16, hjust = 0.5),
    axis.text = element_text(size = 11),
    panel.grid.minor = element_blank()
  )
ggsave("Final_Graph/OBJ 3/02_Server_Downtime.png", graph3_2, 
       width = 10, height = 6, dpi = 300)
print(graph3_2)
cat("✓ Graph saved: 02_Server_Downtime.png\n")
#-------------------------------------------------------------------------------
# GRAPH 3_3: Average Loss by Server
#-------------------------------------------------------------------------------
cat("\n--- Generating 3_3: Average Loss by Server ---\n")
graph3_3 <- ggplot(head(server_stats, 10), 
                  aes(x = reorder(WebServer, Avg_Loss), y = Avg_Loss)) +
  geom_bar(stat = "identity", fill = "#16A085", alpha = 0.8, width = 0.7) +
  geom_text(aes(label = paste0("$", comma(round(Avg_Loss)))), 
            hjust = -0.1, size = 4, fontface = "bold") +
  coord_flip() +
  labs(
    title = "Average Financial Loss by Web Server Version (Top 10)",
    x = "Web Server Version",
    y = "Average Financial Loss ($)"
  ) +
  scale_y_continuous(labels = comma) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 16, hjust = 0.5),
    axis.text = element_text(size = 11),
    panel.grid.minor = element_blank()
  )
ggsave("Final_Graph/OBJ 3/03_Server_Loss.png", graph3_3, 
       width = 10, height = 6, dpi = 300)
print(graph3_3)
cat("✓ Graph saved: 03_Server_Loss.png\n")
#-------------------------------------------------------------------------------
# GRAPH 3_4: Server Comparison - Multi-Metric
#-------------------------------------------------------------------------------
cat("\n--- Generating 3_4: Server Comparison ---\n")
server_comparison <- head(server_stats, 10) %>%
  mutate(
    Norm_Count = Count / max(Count),
    Norm_DownTime = Avg_DownTime / max(Avg_DownTime),
    Norm_Loss = Avg_Loss / max(Avg_Loss)
  ) %>%
  select(WebServer, Norm_Count, Norm_DownTime, Norm_Loss) %>%
  pivot_longer(cols = c(Norm_Count, Norm_DownTime, Norm_Loss), 
               names_to = "Metric", values_to = "Normalized_Value") %>%
  mutate(Metric = recode(Metric,
                        "Norm_Count" = "Frequency",
                        "Norm_DownTime" = "Avg Downtime",
                        "Norm_Loss" = "Avg Loss"))
graph3_4 <- ggplot(server_comparison, 
                  aes(x = WebServer, y = Normalized_Value, fill = Metric)) +
  geom_bar(stat = "identity", position = "dodge", alpha = 0.8, width = 0.7) +
  scale_fill_manual(values = c("#E74C3C", "#3498DB", "#2ECC71")) +
  labs(
    title = "Web Server Multi-Metric Comparison (Normalized)",
    subtitle = "All metrics scaled 0-1 for comparison",
    x = "Web Server Version",
    y = "Normalized Value (0-1 scale)",
    fill = "Metric"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 16, hjust = 0.5),
    plot.subtitle = element_text(size = 11, hjust = 0.5),
    axis.text.x = element_text(angle = 45, hjust = 1, size = 10),
    legend.position = "top",
    panel.grid.minor = element_blank()
  )
ggsave("Final_Graph/OBJ 3/04_Server_Comparison.png", graph3_4, 
       width = 12, height = 6, dpi = 300)
print(graph3_4)
cat("✓ Graph saved: 04_Server_Comparison.png\n")