library(dplyr)
library(readr)
library(readxl)
library(lubridate)


# 1. IMPORT
# This ensures all relative file paths work correctly when the code is run
setwd("F:\\year2 semester1\\Programming for Data Analysis")

# Display current working directory to verify it was set correctly
getwd()

p1 <- read_csv("HackingData_Part1.csv")
p2 <- read_excel("HackingData_Part2.xlsx")
p3 <- read_delim("HackingData_Part3.txt", delim = "\t")

# 2. STANDARDIZE TYPES 
# We force Date, Ransom, DownTime, and Loss to Character in ALL files.
# This ensures bind_rows() will never see a type mismatch.
p1 <- p1 %>% mutate(across(c(Date, Ransom, DownTime, Loss), as.character))
p2 <- p2 %>% mutate(across(c(Date, Ransom, DownTime, Loss), as.character))
p3 <- p3 %>% mutate(across(c(Date, Ransom, DownTime, Loss), as.character))

# 3. COMBINE & REMOVE REDUNDANCY
# Now we can safely combine and immediately remove duplicates
combined_data <- bind_rows(p1, p2, p3) %>%
  distinct()

# 4. CLEANING & IMPUTATION
combined_data <- combined_data %>%
  mutate(
    # Fix Date: Parse the mixed formats
    Date = parse_date_time(Date, orders = c("dmy", "mdy", "ymd")),
    
    # Fix "one million" string seen in your screenshot before converting
    Loss = ifelse(Loss == "one million", "1000000", Loss),
    
    # Convert to Numeric (Non-numeric strings become NA automatically)
    Ransom = as.numeric(Ransom),
    DownTime = as.numeric(DownTime),
    Loss = as.numeric(Loss)
  ) %>%


# 5. VERIFY
glimpse(combined_data)

# Convert the 'Date' column from POSIXct to Date class
combined_data <- combined_data %>%
  mutate(Date = as.Date(Date))

# Check the structure again to confirm it says 'Date' instead of 'POSIXct'
str(combined_data)

# Optional: Turn text "NULL" and "UNKNOWN" into real NA values
combined_data <- combined_data %>%
  mutate(
    Country = na_if(Country, "UNKNOWN"),
    Encoding = na_if(Encoding, "NULL"),
    WebServer = na_if(WebServer, "Unknown")
  )

# Get the numbers for your report
nrow(combined_data)        # Total number of attacks 
length(unique(combined_data$Country)) # How many unique countries?
summary(combined_data$Loss) # Range of financial loss (Min to Max)

# Save the clean data for your group members
write_csv(combined_data, "HackingData_Cleaned_Group.csv")
# Check if the file exists in the directory
file.exists("HackingData_Cleaned_Group.csv")
