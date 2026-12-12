#STAT 4110 Final Project - Predicting Percent Body Fat from Body Measurements
#Data: fat.dat.txt (252 men)

dir.create("figures", showWarnings = FALSE)

#1. Read the data and give the columns names
fat <- read.table("fat.dat.txt", header = FALSE)
names(fat) <- c("case", "brozek", "siri", "density", "age", "weight", "height",
                "bmi", "ffweight", "neck", "chest", "abdomen", "hip", "thigh",
                "knee", "ankle", "biceps", "forearm", "wrist")
head(fat)
summary(fat)

#2. Clean the data (errors listed in the data description pdf)
#Case 42 has a height of 29.5 inches, which should be 69.5
fat$height[fat$case == 42] <- 69.5

#Case 182 has 0% body fat, which is impossible, so remove it
fat <- subset(fat, case != 182)
nrow(fat)

#Keep only body fat and the 13 measurements we can use as predictors.
#siri, density and ffweight are calculated from body fat itself, and bmi is
#just weight and height combined, so they are left out.
dat <- fat[, c("brozek", "age", "weight", "height", "neck", "chest", "abdomen",
               "hip", "thigh", "knee", "ankle", "biceps", "forearm", "wrist")]

#3. Explore the data
mean(dat$brozek)
sd(dat$brozek)
hist(dat$brozek, main = "Percent body fat", xlab = "% body fat", col = "darkcyan")

#Correlation of each measurement with body fat
cors <- cor(dat)[-1, "brozek"]
cors <- sort(cors)
round(cors, 2)

png("figures/fig1_correlations.png", width = 1800, height = 1200, res = 220)
par(mar = c(4.5, 6, 1, 2))
barplot(cors, horiz = TRUE, las = 1, col = "darkcyan", border = NA,
        xlim = c(-0.1, 1), xlab = "Correlation with % body fat")
dev.off()

#Scatterplot of the strongest one: abdomen
png("figures/fig2_abdomen_scatter.png", width = 1800, height = 1300, res = 220)
par(mar = c(4.5, 4.5, 1, 1))
plot(dat$abdomen, dat$brozek, pch = 19, col = "darkcyan",
     xlab = "Abdomen circumference (cm)", ylab = "% body fat")
abline(lm(brozek ~ abdomen, data = dat), col = "orangered3", lwd = 3)
dev.off()

#4. Model 1: simple linear regression with abdomen only
model1 <- lm(brozek ~ abdomen, data = dat)
summary(model1)

#5. Model 2: multiple regression with all 13 measurements
model2 <- lm(brozek ~ ., data = dat)
summary(model2)

#6. Model 3: backward elimination
#Start with all 13 and remove the variable with the biggest p-value,
#one at a time, until every p-value is below 0.05.
model3 <- model2
model3 <- update(model3, . ~ . - knee);   summary(model3)   #p = 0.95
model3 <- update(model3, . ~ . - chest);  summary(model3)   #p = 0.72
model3 <- update(model3, . ~ . - height); summary(model3)   #p = 0.81
model3 <- update(model3, . ~ . - ankle);  summary(model3)   #p = 0.43
model3 <- update(model3, . ~ . - biceps); summary(model3)   #p = 0.30
model3 <- update(model3, . ~ . - hip);    summary(model3)   #p = 0.15
model3 <- update(model3, . ~ . - neck);   summary(model3)   #p = 0.08
model3 <- update(model3, . ~ . - thigh);  summary(model3)   #p = 0.07
model3 <- update(model3, . ~ . - age);    summary(model3)   #p = 0.17
#All remaining p-values are below 0.05, so this is the final model
summary(model3)

#7. Compare the three models
results <- data.frame(
  model = c("Abdomen only", "All 13", "Final (4)"),
  num_predictors = c(1, 13, 4),
  R2 = c(summary(model1)$r.squared, summary(model2)$r.squared,
         summary(model3)$r.squared),
  adj_R2 = c(summary(model1)$adj.r.squared, summary(model2)$adj.r.squared,
             summary(model3)$adj.r.squared),
  typical_error = c(summary(model1)$sigma, summary(model2)$sigma,
                    summary(model3)$sigma)
)
results

png("figures/fig5_model_comparison.png", width = 1800, height = 1100, res = 220)
par(mar = c(4.5, 4.5, 1, 1))
bp <- barplot(results$adj_R2, names.arg = c("Abdomen only (1)", "All 13", "Final (4)"),
              col = c("darkcyan", "darkcyan", "orangered3"), border = NA,
              ylim = c(0, 0.85), ylab = "Adjusted R-squared")
text(bp, results$adj_R2 + 0.04, round(results$adj_R2, 2), font = 2)
dev.off()

#8. Check the final model
#Standard residual plots
par(mfrow = c(2, 2))
plot(model3)
par(mfrow = c(1, 1))

png("figures/fig4_pred_vs_actual.png", width = 1600, height = 1400, res = 220)
par(mar = c(4.5, 4.5, 1, 1))
plot(fitted(model3), dat$brozek, pch = 19, col = "darkcyan",
     xlab = "Predicted % body fat", ylab = "Measured % body fat")
abline(0, 1, col = "orangered3", lwd = 3)
dev.off()

png("figures/fig6_residuals.png", width = 1800, height = 1200, res = 220)
par(mar = c(4.5, 4.5, 1, 1))
plot(fitted(model3), residuals(model3), pch = 19, col = "darkcyan",
     xlab = "Predicted % body fat", ylab = "Residual (% points)")
abline(h = 0, col = "orangered3", lwd = 3)
dev.off()

#9. Use the model to predict body fat for one man
#Example: 180 lb, 90 cm abdomen, 29 cm forearm, 18 cm wrist
new_man <- data.frame(weight = 180, abdomen = 90, forearm = 29, wrist = 18)
predict(model3, new_man, interval = "prediction")
