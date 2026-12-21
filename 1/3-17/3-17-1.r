# Exercise 3.17.1 - Chapter 3 of the book "Data Science and Predictive Analytics" by seyyedeh Fatemeh Pakzad

#==================================
# Q3.17.1 = Managing Data in R
#==================================
# Import, Plot, Summarize and Save Data

# install.packages("readxl")
library(readxl)

# Define a function to clean the dataset by removing leading/trailing spaces, converting empty strings to NA, and ensuring proper data types
clean_dataset <- function(df) {
  df <- as.data.frame(df, stringsAsFactors = FALSE)
  names(df) <- make.names(trimws(names(df)), unique = TRUE)
  df[] <- lapply(df, function(col) {
    if (is.character(col)) {
      col_clean <- trimws(col)
      col_clean[col_clean %in% c("", "NA", "N/A", "-")] <- NA
      type.convert(col_clean, as.is = TRUE)
    } else {
      col
    }
  })
  return(df)
}

#----------------------------------
# First Part = SOCR Knee Pain Data (.xlsx)
#----------------------------------
knee_path <- "C:/Users/Paria/Desktop/Masterr/Fundamental of Mathemathics for Data Science/Assignments/1/3-17/SOCR_Data_KneePain.xlsx"

if (!file.exists(knee_path)) {
  knee_path <- file.choose()
}

knee_data <- read_excel(knee_path, sheet = 1)
knee_data <- clean_dataset(knee_data)

cat("\n--- Knee Pain Data Dimensions ---\n")
print(dim(knee_data))
str(knee_data)
summary(knee_data)

# Save the cleaned dataset locally as a CSV file
write.csv(knee_data, "SOCR_KneePainData.csv", row.names = FALSE)

# Plot histograms and boxplots for numeric variables in the Knee Pain dataset
num_cols_knee <- names(knee_data)[sapply(knee_data, is.numeric)]
if (length(num_cols_knee) > 0) {
  first_num <- num_cols_knee[1]
  par(mfrow = c(1, 2), mar = c(5, 5, 4, 2))

  hist(
    knee_data[[first_num]],
    probability = TRUE,
    main = paste("Histogram & Density:", first_num),
    xlab = first_num,
    col  = "#37c6f6",
    border = "white"
  )
  if (sum(!is.na(knee_data[[first_num]])) > 1) {
    lines(density(knee_data[[first_num]], na.rm = TRUE), col = "red", lwd = 2)
  }

  boxplot(
    knee_data[[first_num]],
    main = paste("Boxplot:", first_num),
    ylab = first_num,
    col  = "#5ffb8e"
  )
  par(mfrow = c(1, 1))
}

#----------------------------------
# Second Part = ALS Case-Study Data (.csv)
#----------------------------------
als_path <- "C:/Users/Paria/Desktop/Masterr/Fundamental of Mathemathics for Data Science/Assignments/1/3-17/ALS_TrainingData_2223.csv"

if (file.exists(als_path)) {
  als_data <- read.csv(als_path, header = TRUE, stringsAsFactors = FALSE)
} else {
  als_data <- read.csv(file.choose(), header = TRUE, stringsAsFactors = FALSE)
}
als_data <- clean_dataset(als_data)

cat("\n--- ALS Data Dimensions ---\n")
print(dim(als_data))
str(als_data)
summary(als_data)

# Save the cleaned dataset locally as a CSV file
write.csv(als_data, "ALS_CaseStudy_Saved.csv", row.names = FALSE)

# Plot histograms and boxplots for numeric variables in the ALS dataset
num_cols_als <- names(als_data)[sapply(als_data, is.numeric)]
col1 <- if ("Age_mean" %in% num_cols_als) "Age_mean" else num_cols_als[1]
col2 <- if ("ALSFRS_slope" %in% num_cols_als) "ALSFRS_slope" else num_cols_als[min(2, length(num_cols_als))]

if (length(num_cols_als) >= 1) {
  par(mfrow = c(1, 3), mar = c(5, 5, 4, 2))

  hist(
    als_data[[col1]],
    probability = TRUE,
    main = paste("Histogram:", col1),
    xlab = col1,
    col  = "#47c0f0",
    border = "white"
  )
  if (sum(!is.na(als_data[[col1]])) > 1) {
    lines(density(als_data[[col1]], na.rm = TRUE), col = "red", lwd = 2)
  }

  boxplot(
    als_data[[col2]],
    main = paste("Boxplot:", col2),
    ylab = col2,
    col  = "#fcbc45"
  )

  if (sum(!is.na(als_data[[col1]])) > 1) {
    plot(
      density(als_data[[col1]], na.rm = TRUE),
      main = paste("Density:", col1),
      xlab = col1,
      col  = "darkgreen",
      lwd  = 2
    )
  }

  par(mfrow = c(1, 1))
}