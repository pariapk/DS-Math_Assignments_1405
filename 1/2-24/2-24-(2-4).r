#Exercise 2.24.1 - 2.24.4 - Chapter 2 of the book "DataScience and Predictive Analytics" by Seyyedeh Fatemeh Pakzad

# Read the Records from the CSV file
#===========================================================================
# Q2.24.2 = reshape the parkinson's dataset data from «long» to «wide long»
#===========================================================================

# Load data from the CSV file(in this folder)
PD_data <- read.csv("C:/Users/Paria/Desktop/Masterr/Fundamental of Mathemathics for Data Science/Assignments/1/2-24/SCOR Parkinson table - Sheet1.csv", header = TRUE, stringsAsFactors = FALSE)

# Inspect The column names and sdimentions
dim(PD_data)
colnames(PD_data)

#Choose the 5 variables of the dataset with Cases and time ids 
#to reshape the data from long to wide format
selected_variables <- c("Age", "Weight", "L_caudate_Volume","R_fusiform_gyrus_Volume", "Sex")
id_col   <- "Cases"
time_col <- "Time"
cols_for_reshape <- unique(c(id_col, time_col, selected_variables))
PD_long_subset <- PD_data[, cols_for_reshape]

# Reshape from long to wide format
PD_wide <- reshape(
  data      = PD_long_subset,
  idvar     = id_col,
  timevar   = time_col,
  direction = "wide"
)

head(PD_wide)
write.csv(PD_wide, "C:/Users/Paria/Desktop/Masterr/Fundamental of Mathemathics for Data Science/Assignments/1/2-24/SOCR_PD_Wide.csv", row.names = FALSE)


#===================================================================================
# Q2.24.3 = Create a DataFrame of SCOR Parkinson's dataset and make a Summary of it
#===================================================================================
PD_df <- as.data.frame(PD_data)

# Make a summary of 3 variables of the DataFrame
summary(PD_df[, c("Age", "Weight", "L_caudate_Volume")])


#==================================
# Q2.24.4 = Data Stratification 
#==================================
#1.Extract the first 10 subjects
#2.Find the cases for which L_caudate_ComputeArea < 600
#3.Sort the subjects based on L_caudate_Volume
#4.Gernerate frequency and probability tables for sex and Age
#5.Compute the mean Age and the correlation between Age and Weight
#6.Plot Histogram and density of R_fusiform_gyrus_Volume and scatterplot of L_fusiform_gyrus_Volume and R_fusiform_gyrus_Volume

#1.Extract the first 10 subjects
first_10_subjects <- subset(PD_df, Cases %in% unique(PD_df$Cases)[1:10])
head(first_10_subjects)
length(unique(first_10_subjects$Cases))

#2.Find the cases for which L_caudate_ComputeArea < 600
caudate_lt_600 <- subset(PD_df, L_caudate_ComputeArea < 600)
head(caudate_lt_600)

#3.Sort the subjects based on L_caudate_Volume
sorted_PD <- PD_df[order(PD_df$L_caudate_Volume), ]
head(sorted_PD)

#4.Gernerate frequency and probability tables for sex and Age
freq_sex <- table(PD_df$Sex, useNA = "ifany")
freq_age <- table(PD_df$Age, useNA = "ifany")
#sex and age frequency tables
print(freq_sex)
print(prop.table(freq_sex))
print(freq_age)
print(prop.table(freq_age))

#5.Compute the mean Age and the correlation between Age and Weight
mean_age <- mean(PD_df$Age, na.rm = TRUE)
correlation_age_weight <- cor(PD_df$Age, PD_df$Weight, use = "complete.obs")
cat("Mean Age:", mean_age, "\nCorrelation between Age and Weight:", correlation_age_weight, "\n")


#6.Plot Histogram and density of R_fusiform_gyrus_Volume and scatterplot of L_fusiform_gyrus_Volume and R_fusiform_gyrus_Volume
par(mfrow = c(1, 2))    # Set up the plotting area for two plots side by side
hist(PD_df$R_fusiform_gyrus_Volume, probability = TRUE, main = "Histogram of R_fusiform_gyrus_Volume", xlab = "R_fusiform_gyrus_Volume", col = "#3dc2ee", border = "#ffffff")
lines(density(PD_df$R_fusiform_gyrus_Volume, na.rm = TRUE), col = "#f0319e", lwd = 2)
plot(PD_df$L_fusiform_gyrus_Volume, PD_df$R_fusiform_gyrus_Volume, main = "Scatterplot of L vs R fusiform gyrus Volume", xlab = "L_fusiform_gyrus_Volume", ylab = "R_fusiform_gyrus_Volume", col = "#1e6c28", pch = 19)

par(mfrow = c(1, 1))    # Reset the plotting area to default

