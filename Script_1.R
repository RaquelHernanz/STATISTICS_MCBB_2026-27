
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

#----------------- IMPORTS --------------------------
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
print(mean(fish$Pumpkinseed))
print(sd(fish$Pumpkinseed))

# 1. Count starting at 0. 
# 2. R returns TRUE when no fish were recorded and FALSE in all other cases. 
# 3. sum() counts the TRUE values and shows the total.
print(sum(fish$Pumpkinseed == 0))
