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

# Pairwise scatterplot matrix and correlation matrix among quantitative variables
pairs(prostate[, quant_vars],
      main = "Scatterplot Matrix of Quantitative Variables",
      pch = 19, col = rgb(0, 0, 1, 0.5))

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