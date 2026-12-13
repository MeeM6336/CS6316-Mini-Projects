prostate <- read.csv("prostate_cancer-3.csv")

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
par(mfrow = c(2, 2), mar = c(2, 2, 2, 1))
for (v in quant_vars) {
  hist(prostate[[v]],
       main = paste("Histogram of", v),
       xlab = v,
       col = "lightblue",
       border = "white")
}
par(mfrow = c(1, 1))

# Boxplots of quantitative variables 
par(mfrow = c(2, 4), mar = c(2, 2, 2, 1))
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

# ---------------------------------------------------------
# Model Evaluation
# ---------------------------------------------------------

# Install once in the Console if needed: install.packages("lmtest")
library(lmtest)

# Model performance
print(summary(fit_final))

# Diagnostic plots
par(mfrow = c(2, 2), mar = c(4, 4, 2, 1))
plot(fit_final)
par(mfrow = c(1, 1))

# Normality test
print(shapiro.test(residuals(fit_final)))

# Constant variance test
print(bptest(fit_final))

# Linearity / model specification test
print(resettest(fit_final, power = 2, type = "fitted"))

# Independence is assumed for distinct patients; it cannot be verified
# from the available study information alone.
# RESET indicates possible nonlinearity in the retained model.

# Influential observations
cook <- cooks.distance(fit_final)
print(max(cook))
print(which.max(cook))
print(which(cook > 4 / nobs(fit_final)))

# ---------------------------------------------------------
# PSA Prediction
# ---------------------------------------------------------

# Sample means of all quantitative predictors
predictor_means <- colMeans(prostate[, c("cancervol", "weight", "age",
                                       "benpros", "capspen", "gleason")])
print(predictor_means)

# Most frequent category of vesinv
print(table(prostate$vesinv))
vesinv_mode <- names(which.max(table(prostate$vesinv)))

# New patient using predictors retained in fit_final
new_patient <- data.frame(
  cancervol = mean(prostate$cancervol),
  benpros = mean(prostate$benpros),
  vesinv = factor(vesinv_mode, levels = levels(prostate$vesinv)),
  gleason = mean(prostate$gleason)
)
print(new_patient)

# Predict log(PSA) and back-transform to the original PSA scale
predicted_log_psa <- predict(fit_final, newdata = new_patient)
predicted_psa <- exp(predicted_log_psa)
print(predicted_log_psa)
print(predicted_psa)

# Optional: estimate conditional mean under normal, constant-variance log errors
predicted_mean_psa <- exp(predicted_log_psa + sigma(fit_final)^2 / 2)
print(predicted_mean_psa)
