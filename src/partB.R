mean_val <- mean(income)
sd_val <- sd(income)

within_1sd <- mean(income > mean_val - sd_val & income < mean_val + sd_val)
within_2sd <- mean(income > mean_val - 2*sd_val & income < mean_val + 2*sd_val)
within_3sd <- mean(income > mean_val - 3*sd_val & income < mean_val + 3*sd_val)

within_1sd
within_2sd
within_3sd

#QQplot
qqnorm(income)
qqline(income, col="red")

#Shapiro-Wilk Test
shapiro.test(income)

