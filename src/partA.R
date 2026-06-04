data <- read.csv("Mall_Customers.csv")

#Import data
income <- data$Annual.Income..k..
score <- data$Spending.Score..1.100.

#Mode Function
mode_func <- function(x) {
  ux <- unique(x)
  ux[which.max(tabulate(match(x, ux)))]
}

########################################################
########################################################
#Part A
# Annual Income Results

cat("Annual Income Results\n")
cat("Mean:", round(mean_income, 2), "\n")
cat("Median:", round(median_income, 2), "\n")
cat("Mode:", mode_income, "\n")
cat("Standard Deviation:", round(sd_income, 2), "\n")
cat("Variance:", round(variance_income, 2), "\n")
cat("Range:", range_income[1], "to", range_income[2], "\n")
cat("Q1:", q1_income, "\n")
cat("Q3:", q3_income, "\n")
cat("IQR:", IQR_income, "\n")
cat("Coefficient of Variation:", round(cs_income, 4), "\n\n")

########################################################
# Spending Score Results

cat("Spending Score Results\n")
cat("Mean:", round(mean_score, 2), "\n")
cat("Median:", round(median_score, 2), "\n")
cat("Mode:", mode_func(score), "\n")
cat("Standard Deviation:", round(sd_score, 2), "\n")
cat("Variance:", round(variance_score, 2), "\n")
cat("Range:", range_score[1], "to", range_score[2], "\n")
cat("Q1:", q1_score, "\n")
cat("Q3:", q3_score, "\n")
cat("IQR:", IQR_score, "\n")
cat("Coefficient of Variation:", round(cv_score, 4), "\n")

########################################################
#Graph
#Histogram
hist(income, col="cyan",  main="Histogram of Annual Income")    #income
hist(score, col="green",  main="Histogram of Spending Score(1-100)")    #score

#Boxplot
boxplot(income, horizontal=TRUE, main="Boxplot of Annual Income")    #income
boxplot(score, horizontal=TRUE,  main="Boxplot of Spending Score(1-100)")    #score

########################################################
########################################################
#Part B(annual income)
# Mean and standard deviation
mean_income <- mean(income)
sd_income <- sd(income)

########################################################
# Empirical Rule
# 68%
lower_68 <- mean_income - sd_income
upper_68 <- mean_income + sd_income
within_68 <- mean(income >= lower_68 & income <= upper_68)

# 95%
lower_95 <- mean_income - 2 * sd_income
upper_95 <- mean_income + 2 * sd_income
within_95 <- mean(income >= lower_95 & income <= upper_95)

# 99.7%
lower_997 <- mean_income - 3 * sd_income
upper_997 <- mean_income + 3 * sd_income
within_997 <- mean(income >= lower_997 & income <= upper_997)

cat("68% range: ", round(lower_68, 2), "to", round(upper_68, 2), 
    "\nProportion within 1 SD:", round(within_68 * 100, 2), "%\n")
cat("95% range: ", round(lower_95, 2), "to", round(upper_95, 2), 
    "\nProportion within 2 SD:", round(within_95 * 100, 2), "%\n")
cat("99.7% range: ", round(lower_997, 2), "to", round(upper_997, 2), 
    "\nProportion within 3 SD:", round(within_997 * 100, 2), "%\n")

########################################################
# QQ Plot
qqnorm(income, main="QQ Plot of Annual Income")
qqline(income, col="red", lwd=2)

########################################################
# Shapiro-Wilk Test
shapiro.test(income)

########################################################
########################################################
# Part C
# Install and load ggplot2
install.packages("ggplot2")
library(ggplot2)

########################################################
# Scatter Plot with Regression Line
ggplot(data, aes(x = income, y = score)) +
  geom_point(color = "blue", alpha = 0.6) +
  geom_smooth(method = "lm", se = FALSE, color = "red") +
  labs(title = "Annual Income vs Spending Score", x = "Annual Income", y = "Spending Score") +
  theme_minimal()

########################################################
# Pearson Correlation
Sxx <- var(income)
Syy <- var(score)
Sxy <- cov(income, score)

r <- Sxy / sqrt(Sxx * Syy)
r

########################################################
# Coefficient of Determination
r_squared <- r^2
r_squared