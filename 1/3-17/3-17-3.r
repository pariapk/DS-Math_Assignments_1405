# Exercise 3.17.3 - Chapter 3 of the book "Data Science and Predictive Analytics" by seyyedeh Fatemeh Pakzad

#==================================
# Q3.17.3 = Missing data
#==================================
# 1. Introduce artificial missing data (MCAR)
# 2. Impute missing values (Mean & Median imputation)
# 3. Compare Original, Incomplete, and Imputed data

set.seed(42)  # Reproducibility of the results

# Import the ALS dataset (CSV format)
als_path <- "C:/Users/Paria/Desktop/Masterr/Fundamental of Mathemathics for Data Science/Assignments/1/3-17/ALS_TrainingData_2223.csv"

if (file.exists(als_path)) {
  als_data <- read.csv(als_path, header = TRUE, stringsAsFactors = FALSE)
} else {
  als_data <- read.csv(file.choose(), header = TRUE, stringsAsFactors = FALSE)
}

# Select a important numeric variable for testing (e.g., Age_mean)
orig_age <- als_data$Age_mean


# Step 1: Introduce 10% missing data randomly
n <- length(orig_age)
missing_rate <- 0.10
missing_idx <- sample(seq_len(n), size = floor(n * missing_rate))

inc_age <- orig_age
inc_age[missing_idx] <- NA

cat("Total number of observations:", n, "\n")
cat("Number of missing values introduced:", sum(is.na(inc_age)), "\n\n")


# Step 2: Imputation (Mean & Median)
# Method 1: Imputation with Mean
imp_mean <- inc_age
imp_mean[is.na(imp_mean)] <- mean(inc_age, na.rm = TRUE)

# Method 2: Imputation with Median
imp_median <- inc_age
imp_median[is.na(imp_median)] <- median(inc_age, na.rm = TRUE)

# Step 3: Compare statistical properties between Original, Incomplete, and Imputed
stats_table <- data.frame(
  Dataset = c("Original", "Incomplete (10% NA)", "Imputed (Mean)", "Imputed (Median)"),
  N_Valid = c(sum(!is.na(orig_age)), sum(!is.na(inc_age)), sum(!is.na(imp_mean)), sum(!is.na(imp_median))),
  Mean = c(mean(orig_age, na.rm = TRUE), mean(inc_age, na.rm = TRUE), mean(imp_mean, na.rm = TRUE), mean(imp_median, na.rm = TRUE)),
  Median = c(median(orig_age, na.rm = TRUE), median(inc_age, na.rm = TRUE), median(imp_mean, na.rm = TRUE), median(imp_median, na.rm = TRUE)),
  SD = c(sd(orig_age, na.rm = TRUE), sd(inc_age, na.rm = TRUE), sd(imp_mean, na.rm = TRUE), sd(imp_median, na.rm = TRUE)),
  RMSE_on_Missing = c(0, NA, sqrt(mean((orig_age[missing_idx] - imp_mean[missing_idx])^2)), sqrt(mean((orig_age[missing_idx] - imp_median[missing_idx])^2))))

print(stats_table)


# step 4: Visual Comparison of Original, Incomplete, and Imputed Data
par(mfrow = c(1, 2), mar = c(5, 5, 4, 2))

# Density Plot Comparison
plot(
  density(orig_age, na.rm = TRUE),
  main = "Density: Original vs Imputed (Age_mean)",
  xlab = "Age_mean",
  col  = "black",
  lwd  = 2,
  ylim = c(0, max(density(imp_mean)$y, density(imp_median)$y) * 1.1)
)
lines(density(inc_age, na.rm = TRUE), col = "gray50", lwd = 2, lty = 2)
lines(density(imp_mean), col = "#1f77b4", lwd = 2, lty = 3)
lines(density(imp_median), col = "#d62728", lwd = 2, lty = 4)
legend(
  "topright",
  legend = c("Original", "Incomplete", "Imputed (Mean)", "Imputed (Median)"),
  col    = c("black", "gray50", "#1f77b4", "#d62728"),
  lty    = c(1, 2, 3, 4),
  lwd    = 2,
  cex    = 0.8
)

# Boxplot Comparison
boxplot(
  list(Original = orig_age, Incomplete = inc_age, Mean_Imp = imp_mean, Median_Imp = imp_median),
  main = "Boxplot Comparison (Age_mean)",
  ylab = "Age_mean",
  col  = c("#a6cee3", "#d9d9d9", "#1f77b4", "#fb9a99")
)

par(mfrow = c(1, 1))