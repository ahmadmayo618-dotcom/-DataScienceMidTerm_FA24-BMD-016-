# =========================
# Task 1: Data Import
# =========================

# Import libraries
library(readr)
library(dplyr)

# Import dataset 
data <- read.csv("C:\\Users\\LENOVO\\Downloads\\openaq_location_6119237_measurments.csv")

# Check first few rows
head(data)

# Check structure
str(data)

# Summary statistics
summary(data)


# Check first few rows
head(data)

# Structure of dataset
str(data)

# Summary statistics
summary(data)

# Number of rows and columns
cat("Number of Rows:", nrow(data), "\n")
cat("Number of Columns:", ncol(data), "\n")

# Data types of each column
sapply(data, class)

# Missing values per column
colSums(is.na(data))
# Load required packages
library(dplyr)
library(lubridate)

# 1️⃣ Check missing values in each column
colSums(is.na(data))  # Shows how many missing values per column

# 2️⃣ Handle missing values
# Example: Remove rows with missing pollutant values
data <- na.omit(data)  # Removes all rows containing NA values

# 3️⃣ Detect and remove duplicate records
data <- distinct(data)  # Removes duplicate rows

# 4️⃣ Rename columns for clarity and consistency
# Example: (Change names according to your dataset)
colnames(data) <- c("Location", "City", "Country", "Parameter", "Value", "Unit", "DateUTC", "Latitude", "Longitude")

# 5️⃣ Convert variables to correct data types
data$Value <- as.numeric(data$Value)       
data$Country <- as.factor(data$Country)    
data$Parameter <- as.factor(data$Parameter)

# 6️⃣ Standardize date/time format
data$DateUTC <- ymd_hms(data$DateUTC)  # Convert to proper datetime format

# 7️⃣ Identify and handle outliers (IQR method)
Q1 <- quantile(data$Value, 0.25, na.rm = TRUE)
Q3 <- quantile(data$Value, 0.75, na.rm = TRUE)
IQR_value <- Q3 - Q1

# Filter out extreme outliers
data <- data %>%
  filter(Value > (Q1 - 1.5 * IQR_value) & Value < (Q3 + 1.5 * IQR_value))

# ✅ Data cleaned successfully
summary(data)

library(ggplot2)
library(GGally)
library(ggcorrplot)

# a) 📈 Descriptive Statistics
data %>%
  summarise(
    Mean = mean(Value, na.rm = TRUE),
    Median = median(Value, na.rm = TRUE),
    Variance = var(Value, na.rm = TRUE),
    SD = sd(Value, na.rm = TRUE)
  )

# Correlation matrix (for numeric columns only)
num_data <- select_if(data, is.numeric)
corr_matrix <- cor(num_data, use = "complete.obs")
ggcorrplot(corr_matrix, lab = TRUE)

# b) 🖼️ Visual Analysis

# Histogram of pollutant values
ggplot(data, aes(x = Value)) +
  geom_histogram(binwidth = 5, fill = "skyblue", color = "black") +
  labs(title = "Distribution of Pollutant Concentrations", x = "Concentration", y = "Count")

# Boxplot of pollutant variation by country
ggplot(data, aes(x = Country, y = Value, fill = Country)) +
  geom_boxplot() +
  labs(title = "Pollutant Concentration by Country", x = "Country", y = "Concentration")

# Time series trend (if date column available)
ggplot(data, aes(x = DateUTC, y = Value, color = Parameter)) +
  geom_line() +
  labs(title = "Pollution Trend Over Time", x = "Date", y = "Concentration")

# Correlation Heatmap
ggcorrplot(corr_matrix, lab = TRUE)
