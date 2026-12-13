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
#   - SO3 - sulfate concentration (mg/litre)
#   - Temp - water temperature (in degree C).

##################################################################################

#------------------------------- IMPORTS -----------------------------------------
# - readxl import the Excel data 
# - lmtest to test for constant residual variance

library(readxl)
library(lmtest)

######################## Data and unit of analysis #####################

# Each row represents a 75 m stream section. SO4 is the workbook column for sulfate.
fish <- read_excel("Pumpkinseed.xlsx")
print(head(fish))

str(fish)

# The summary also shows whether any columns contain missing values.
print(summary(fish))

print(length(fish$Pumpkinseed))
#- 68 sections 

print(mean(fish$Pumpkinseed))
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


####################################################################################

#-------------------- Histogram: distribution of Pumpkinseed -----------------------

# Plot the distribution of Pumpkinseed counts across the 68 stream sections.
#- NOTE: serif is the font; we used intervals of 20 fish

hist(fish$Pumpkinseed,
     breaks = seq(0, 280, by = 20),
     col = "#2C475C",
     family = "serif",
     main = "Distribution of Pumpkinseed counts",
     xlab = "Pumpkinseed per 75 m section")


abline(v = median(fish$Pumpkinseed), col = "lightpink", lty = 2, lwd = 2)


# Conclusion: The distribution is right-skewed. 
# Most reaches had relatively low counts, while a few had very high counts, up 
# to 264 fish. These values help explain why the mean (42.84) is higher than the 
# median (26). 
# The histogram describes the observed counts.


#---------------------------- Abundance and habitat  -----------------------------

#lettering aesthetics
par(family = "serif") 


########### Observed counts against each predictor ##################

plot(Pumpkinseed ~ Acerage, data = fish,
     main = "A. Pumpkinseed Abundance vs. Drainage Area",
     xlab = "Drainage area (acres)", ylab = "Pumpkinseed per 75 m section")

plot(Pumpkinseed ~ DO2, data = fish,
     main = "B. Pumpkinseed Abundance vs. Dissolved Oxygen",
     xlab = "Dissolved oxygen (mg/L)", ylab = "Pumpkinseed per 75 m section")

plot(Pumpkinseed ~ Maxdepth, data = fish,
     main = "C. Pumpkinseed Abundance vs. Maximum Depth",
     xlab = "Maximum depth (cm)", ylab = "Pumpkinseed per 75 m section")

plot(Pumpkinseed ~ NO3, data = fish,
     main = "D. Pumpkinseed Abundance vs. Nitrate Concentration",
     xlab = "Nitrate (mg/L)", ylab = "Pumpkinseed per 75 m section")

plot(Pumpkinseed ~ SO4, data = fish,
     main = "E. Pumpkinseed Abundance vs. Sulfate Concentration",
     xlab = "Sulfate (mg/L)", ylab = "Pumpkinseed per 75 m section")

plot(Pumpkinseed ~ Temp, data = fish,
     main = "F. Pumpkinseed Abundance vs. Water Temperature",
     xlab = "Water temperature (°C)", ylab = "Pumpkinseed per 75 m section")


# CONCLUSION: Each point is one section. These plots show unadjusted relationships. 
# The very large counts occur in sections with different combinations of habitat 
# measurements
