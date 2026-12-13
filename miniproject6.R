prostate <- read.csv("prostate_cancer.csv")

# Inspect dataset
dim(prostate)
str(prostate)
summary(prostate)
colSums(is.na(prostate))

# Convert qualitative variable to factor
prostate$vesinv <- factor(prostate$vesinv, levels = c(0, 1), labels = c("No", "Yes"))
table(prostate$vesinv)

# Define quantitative variables
quant_vars <- c("psa", "cancervol", "weight", "age", "benpros", "capspen", "gleason")

# Histograms of response and quantitative predictors
par(mfrow = c(2, 4))
for (v in quant_vars) {
  hist(prostate[[v]],
       main = paste("Histogram of", v),
       xlab = v,
       col = "lightblue",
       border = "white")
}
par(mfrow = c(1, 1))

# Boxplots of quantitative variables 
par(mfrow = c(2, 4))
for (v in quant_vars) {
  boxplot(prostate[[v]],
          main = paste("Boxplot of", v),
          ylab = v,
          col = "lightgray")
}
par(mfrow = c(1, 1))

# Correlation matrix among quantitative variables
round(cor(prostate[, quant_vars]), 3)

# Boxplot of PSA  with qualitative predictor 'vesinv'
par(mfrow = c(1, 2))
boxplot(psa ~ vesinv, data = prostate,
        main = "PSA by Seminal Vesicle Invasion",
        xlab = "Seminal Vesicle Invasion (vesinv)",
        ylab = "PSA Level (mg/ml)",
        col = c("lightblue", "salmon"))

boxplot(log(psa) ~ vesinv, data = prostate,
        main = "log(PSA) by Seminal Vesicle Invasion",
        xlab = "Seminal Vesicle Invasion (vesinv)",
        ylab = "log(PSA)",
        col = c("lightblue", "salmon"))
par(mfrow = c(1, 1))

# ---------------------------------------------------------
# Linear Model Assumptions
# 1. Linearity
# 2. Independent errors
#    - assumed that the sample are representative of the population,
#      erros should be independent (97 subjects are not related to each other)
# 3. Normal errors
# 4. Equal variance
# ---------------------------------------------------------

# ---------------------------------------------------------
# Full model on PSA
# ---------------------------------------------------------

# Fit all predictors on PSA 
fit_psa <- lm(psa ~ cancervol + weight + age + benpros + vesinv + capspen + gleason,
              data = prostate)
summary(fit_psa)

# Plot Residuals vs. Fitted & Normal Q-Q plots
par(mfrow = c(1, 2))
plot(fit_psa, which = 1:2)
par(mfrow = c(1, 1))

# Residuals are clustered around 0 and decrease as fitted values increase -> non-constant variance
# Q-Q plot does not show straight line with left and right bends -> non-normal errors
# => Assumption 3 & 4 are not met, data has a lot of extreme values
# next step: log(PSA)

# ---------------------------------------------------------
# Full model on log(PSA)
# ---------------------------------------------------------
fit_full <- lm(log(psa) ~ cancervol + weight + age + benpros + vesinv + capspen + gleason,
               data = prostate)
summary(fit_full)             

par(mfrow = c(1, 2))
plot(fit_full, which = 1:2)   
par(mfrow = c(1, 1))

# weight, age, capspen have large p-values
# Residuals vs. Fitted: constant near 0 and vertical spreads
# Q-Q plot: close to straight line
# => Assumptions passed
# next step: eliminate redundant predictors

# ---------------------------------------------------------
# Predictor selection using backward elimination by AIC
# ---------------------------------------------------------
fit_back <- step(fit_full, direction = "backward")
# Removes age, then weight, then capspen (AIC: -43.59 -> -45.53 -> -46.93 -> -48.21)
# as predicted from p-values


# ---------------------------------------------------------
# Final model without age, weight, and caspen predictors
# ---------------------------------------------------------
fit_final <- lm(log(psa) ~ cancervol + benpros + vesinv + gleason, data = prostate)

# Partial F-test: H0 = coefficients of weight, age, capspen are all zero
anova(fit_final, fit_full)    # rounded: F = 0.43, p = 0.74 
                              # using alpha = 0.05: F(3,89) = 2.7 -> dropping them is justified

summary(fit_final)            # all predictors significant (p < 0.05); adj R^2 = 0.565

par(mfrow = c(1, 2))
plot(fit_final, which = 1:2) 
par(mfrow = c(1, 1))
# Residuals vs. Fitted and normal Q-Q plots support linear model assumptions