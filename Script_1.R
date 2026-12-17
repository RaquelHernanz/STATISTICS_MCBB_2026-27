################################################################################
#             Pumpkinseed abundance in Maryland stream sections

#                 STATISTICS FOR BIOLOGY PROJECT | GROUP 2 
#      Beatriz Fernandes, Inês Constantino, Inês Rente, Raquel Hernandez

################################################################################

#----------------------------- INFORMATION -------------------------------------

# Data file (in the working directory): Pumpkinseed.xlsx

##### VARIABLES ########
#   - Acerage - area (in acres) drained by the stream,
#   - DO2 - dissolved oxygen (in mg/litre),
#   - Maxdepth - maximum depth (in cm) of the 75-meter section of stream,
#   - NO3 - nitrate concentration (mg/litre)
#   - SO4 - sulfate concentration (mg/litre)
#   - Temp - water temperature (in degree C).
#   - Pumpkinseed - number of Pumpkinseed individuals (response)

#------------------------------- IMPORTS -----------------------------------------
# - readxl import the Excel data 
# - lmtest to test for constant residual variance
# - car for the partial residual plots (crPlots)

library(readxl)
library(lmtest)
library(car)

# Lettering aesthetics for all plots
par(family = "serif")

######################## Data and unit of analysis #####################

# Each row represents a 75 m stream section. SO4 is the workbook column for sulfate.
fish <- read_excel("Pumpkinseed.xlsx")
print(head(fish)) #Works

str(fish)
dim(fish)
print(length(fish$Pumpkinseed))
# 68 sections 

# The summary also shows whether any columns contain missing values.
print(summary(fish))


print(mean(fish$Pumpkinseed))
print(median(fish$Pumpkinseed))
print(sd(fish$Pumpkinseed))

# 1. Count starting at 0. 
# 2. R returns TRUE when no fish were recorded and FALSE in all other cases. 
# 3. sum() counts the TRUE values and shows the total.
print(sum(fish$Pumpkinseed == 0))

sd(fish$Pumpkinseed)
sd(fish$Acerage)
sd(fish$DO2)
sd(fish$Maxdepth)
sd(fish$NO3)
sd(fish$SO4)
sd(fish$Temp)

# The predictors are measured on very different scales (sd of Acerage ~ 7752,
# sd of DO2 ~ 1.03). Their raw coefficients are not comparable, so the final
# model will use standardized coefficients.


#-------------------- Histogram: distribution of Pumpkinseed -----------------------

# Plot the distribution of Pumpkinseed counts across the 68 stream sections.
#- NOTE: we used intervals of 20 fish

hist(fish$Pumpkinseed,
     breaks = seq(0, 280, by = 20),
     col = "#2C475C",
     family = "serif",
     main = "(A) Distribution of Pumpkinseed counts",
     xlab = "Pumpkinseed per 75 m section")
abline(v = median(fish$Pumpkinseed), col = "lightpink", lty = 2, lwd = 2)
abline(v = mean(fish$Pumpkinseed), col = "orange", lty = 2, lwd = 2)
legend("topright", legend = c("Median", "Mean"),
       col = c("lightpink", "orange"), lty = 4, lwd = 4, cex = 0.8)

# Conclusion: The distribution is right-skewed. 
# Most reaches had relatively low counts, while a few had very high counts, up 
# to 264 fish (the long tail in the right of the histogram graph). These values 
# help explain why the mean (42.84) is higher than the median (26). 
# The histogram describes the observed counts.

#-------------------- Boxplot and outliers (1.5 x IQR rule) ------------------------

boxplot(fish$Pumpkinseed, col = "#2C475C",
        main = "(B) Pumpkinseed", ylab = "Pumpkinseed per 75 m section")

q1 <- quantile(fish$Pumpkinseed, 0.25)
q3 <- quantile(fish$Pumpkinseed, 0.75)
IQR_val <- q3 - q1
upper_limit <- q3 + 1.5 * IQR_val
upper_limit
fish[fish$Pumpkinseed > upper_limit, ]

# 7 sections have more than 101.75 fish (outliers in the upper tail).
# 4 of them have a large drainage area (Acerage > 20000 acres).

#---------------------------- Abundance and habitat  -----------------------------


########### Observed counts against each predictor ##################
# Red line: simple regression line of Pumpkinseed on each predictor.

plot(Pumpkinseed ~ Acerage, data = fish,
     main = "A. Drainage Area",
     xlab = "Drainage area (acres)", ylab = "Pumpkinseed per 75 m section")
abline(lm(Pumpkinseed ~ Acerage, data = fish), col = "red", lwd = 2)

plot(Pumpkinseed ~ DO2, data = fish,
     main = "B. Dissolved Oxygen",
     xlab = "Dissolved oxygen (mg/L)", ylab = "Pumpkinseed per 75 m section")
abline(lm(Pumpkinseed ~ DO2, data = fish), col = "red", lwd = 2)

plot(Pumpkinseed ~ Maxdepth, data = fish,
     main = "C. Maximum Depth",
     xlab = "Maximum depth (cm)", ylab = "Pumpkinseed per 75 m section")
abline(lm(Pumpkinseed ~ Maxdepth, data = fish), col = "red", lwd = 2)

plot(Pumpkinseed ~ NO3, data = fish,
     main = "D. Nitrate Concentration",
     xlab = "Nitrate (mg/L)", ylab = "Pumpkinseed per 75 m section")
abline(lm(Pumpkinseed ~ NO3, data = fish), col = "red", lwd = 2)

plot(Pumpkinseed ~ SO4, data = fish,
     main = "E. Sulfate Concentration",
     xlab = "Sulfate (mg/L)", ylab = "Pumpkinseed per 75 m section")
abline(lm(Pumpkinseed ~ SO4, data = fish), col = "red", lwd = 2)

plot(Pumpkinseed ~ Temp, data = fish,
     main = "F. Water Temperature",
     xlab = "Water temperature (°C)", ylab = "Pumpkinseed per 75 m section")
abline(lm(Pumpkinseed ~ Temp, data = fish), col = "red", lwd = 2)

# CONCLUSION: Each point is one section. These plots show unadjusted
# relationships. Abundance tends to increase with drainage area, nitrate and
# maximum depth; the line for sulfate is practically flat. The very large
# counts occur in sections with different combinations of habitat measurements.


#-------------------- Need for a transformation of the response --------------------

# KDE and QQ-plot of the counts and of log(Pumpkinseed + 1).
# + 1 is needed because 4 sections have 0 fish (log(0) is not defined).

log_pumpkin <- log(fish$Pumpkinseed + 1)

hist(fish$Pumpkinseed, probability = TRUE, col = "lightblue",
     main = "Pumpkinseed", xlab = "count")
lines(density(fish$Pumpkinseed), col = "red", lwd = 2)
hist(log_pumpkin, probability = TRUE, col = "lightblue",
     main = "log(Pumpkinseed + 1)", xlab = "log(count + 1)")
lines(density(log_pumpkin), col = "red", lwd = 2)
qqnorm(fish$Pumpkinseed, main = "Pumpkinseed")
qqline(fish$Pumpkinseed, col = "red", lwd = 2)
qqnorm(log_pumpkin, main = "log(Pumpkinseed + 1)")
qqline(log_pumpkin, col = "red", lwd = 2)

# The counts are strongly right-skewed and far from the QQ line; on the log
# scale the distribution is much more symmetric.

#==================================================================================
# QUESTION 1: how do environmental conditions affect Pumpkinseed abundance?
#==================================================================================

#-------------------- Full model on the original scale -----------------------------

model_full <- lm(Pumpkinseed ~ Acerage + DO2 + Maxdepth + NO3 + SO4 + Temp, data = fish)
summary(model_full)
plot(model_full)

shapiro.test(rstandard(model_full))
bptest(model_full)

# Adjusted R^2 = 0.2558 ~ 0.26, and the residuals are clearly not normal
# (Shapiro-Wilk p < 0.001, long right tail) -> So transform the response.


#-------------------- Full model with log(Pumpkinseed + 1) -------------------------

fish$log_pumpkin <- log(fish$Pumpkinseed + 1)

model_log <- lm(log_pumpkin ~ Acerage + DO2 + Maxdepth + NO3 + SO4 + Temp, data = fish)
summary(model_log)

plot(model_log)

shapiro.test(rstandard(model_log))
bptest(model_log)

# Adjusted R^2 rises to 0.3573 ~ 0.36; Breusch-Pagan p = 0.90 (constant variance);
# Shapiro-Wilk p = 0.03 (mild deviation, caused by the sections with 0-1 fish).

#-------------------- Model selection ----------------------------------------------
#-------------------- Diagnostics of the final model -------------------------------
#-------------------- Standardized coefficients ------------------------------------

#==================================================================================
# QUESTION 2: expected number of Pumpkinseed for the new section
#==================================================================================
