#Exercise 2.24.5 - 2.24.6 - Chapter 2 of the book "DataScience and Predictive Analytics" by Seyyedeh Fatemeh Pakzad

#==================================
# Q2.24.5 = Simulation 
#==================================
set.seed(42)    #Reproducibility of the results

# Generate 1000 Standard Normal Variables  
normal_sample <- rnorm(1000, mean=0, sd=1)
# Generate 1200 Cauchy variables
cauchy_sample <- rcauchy(1200, location=0, scale=1)

# Generate 1500 variables with t-student distribution
t_sample <- rt(1500, df=20)

# Two Q-Q plots for the generated samples
par(mfrow=c(1,2), mar=c(5, 5, 4, 2))  # Set up the plotting area

# Plot1 = Q-Q plot for (normal & cauchy) Simulation 
probs <- ppoints(1000)
q_normal <- quantile(normal_sample, probs=probs)
q_cauchy <- quantile(cauchy_sample, probs=probs)

plot(q_normal, q_cauchy, main="Q-Q Plot: Normal(1000) vs Cauchy(1200)", xlab="Quantiles of Normal Distribution", ylab="Quantiles of Cauchy Distribution", pch=16, cex=0.7, col="#1f77b4")
qqline(cauchy_sample, col="red", lwd=2, lty=2)

# Plot2 = Q-Q plot for t-student sample(df=20) vs Normal sample distribution
qqnorm(t_sample, main="Q-Q Plot: t-student(df=20, n=1500)", pch=16, cex=0.6, col="#ff7f0e")
qqline(t_sample, col="red", lwd=2)

par(mfrow=c(1,1))  # Reset plotting area to default

#نرمال در برابر کوشی: توزیع کوشی دم‌های بسیار سنگین‌تری نسبت به نرمال دارد؛ بنابراین نقاط در دو انتها به شدت از خط مرجع منحرف می‌شوند
#تی استیودنت در برابر نرمال: چون درجه آزادی ۲۰ نسبتاً بالاست، شکل آن به نرمال نزدیک است و بخش میانی روی خط می‌نشیند، اما در دم‌ها انحراف خفیفی باقی می‌ماند

#===========================================
# Q2.24.6 = Programming(Arithmetic Average)
#===========================================
#1. Create a function to compute the arithmetic average of a vector
#2. Compare the arithmetic average of a vector with the mean() function of the data that simulated in Q2.24.5

# Define a function to compute the arithmetic average
arithmetic_average <- function(x) {
  # if there are NA values, remove them
  x <- x[!is.na(x)]
  #check if the vector is empty after removing NA values
  if (length(x) == 0) {
    return(NA)  # Return NA if the vector is empty
  }
  return(sum(x) / length(x))
}

# Compare the arithmetic average with the mean() function for the simulated samples in Q2.24.5
samples <- list(Normal = normal_sample, Cauchy = cauchy_sample, T_Student = t_sample)

# Show the results in a data frame
comparison <- data.frame(
    Distribution = names(samples),
    Arithmetic_Average = sapply(samples, arithmetic_average),
    Mean_Function = sapply(samples, mean),
    Difference = sapply(samples, function(x) abs(arithmetic_average(x) - mean(x))),
    Is_Equal = sapply(samples, function(x) isTRUE(all.equal(arithmetic_average(x), mean(x))))
)

print(comparison)