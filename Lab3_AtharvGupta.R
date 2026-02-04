source_dir <- "C:/Users/athar/OneDrive/Desktop/Atharv/SYS 4021/Code"
data_dir <- "C:/Users/athar/OneDrive/Desktop/Atharv/SYS 4021/Data"

setwd(source_dir)

source("AccidentInput.R")

# Switch to data directory
setwd(data_dir)

# Load required libraries
library(ggplot2)
library(psych)
library(lattice)
library(dplyr) 

# Use your custom function to read all csv files into a list
accident_list <- file.inputl("C:/Users/athar/OneDrive/Desktop/Atharv/SYS 4021/Data/traindata2024")

# Combine list into a single data frame
# If you want all columns, you can pass colnames from the first dataset
all_vars <- colnames(accident_list[[1]])
accident_data <- combine.data(accident_list, all_vars)

# Calculate IQR and upper whisker cutoff
Q3 <- quantile(accident_data$ACCDMG, 0.75, na.rm = TRUE)
Q1 <- quantile(accident_data$ACCDMG, 0.25, na.rm = TRUE)
IQR_value <- IQR(accident_data$ACCDMG, na.rm = TRUE)
upper_whisker <- Q3 + 1.5 * IQR_value
upper_whisker

extreme_accidents <- accident_data %>%
  filter(ACCDMG > upper_whisker)

# 3. Remove 9/11 (YEAR = 2001, MONTH = 9, DAY = 11)
extreme_accidents_no911 <- extreme_accidents %>%
  filter(!(YEAR == 2001 & MONTH == 9 & DAY == 11))

upper_whisker

# 4. Remove duplicates using event identifiers
extreme_accidents_nd <- extreme_accidents_no911 %>%
  distinct(INCDTNO, YEAR, MONTH, DAY, TIMEHR, TIMEMIN, .keep_all = TRUE)

# Preview count
nrow(extreme_accidents_nd)


#FIRST LINEAR MODEL

accdmg.lm1 <- lm(ACCDMG ~ TEMP + TRNSPD + CARS + HEADEND1, data = extreme_accidents_nd)

  # View model summary
summary(accdmg.lm1)

par(mfrow = c(2, 2))  # Show 4 plots in one window
plot(accdmg.lm1)
par(mfrow = c(1, 1))  # Reset layout



# Compute Cook's distance for all observations
cooks_d <- cooks.distance(accdmg.lm1)
plot(cooks_d)

#finding which datapoint has this highest cook's distance
max_cook_index <- which.max(cooks_d)
max_cook_index

extreme_accidents_nd[max_cook_index, ]


library(MASS)
# Box–Cox transformation for accdmg.lm1
bc <- boxcox(accdmg.lm1)

# Extract lambda that maximizes the log-likelihood
lambda_opt <- bc$x[which.max(bc$y)]
lambda_opt

round(lambda_opt * 2) / 2 #kind of didnt really need this to round a number lmao

max_loglik <- max(bc$y)
max_loglik


# Apply the Box–Cox transformation to ACCDMG
if (abs(lambda_opt) < 1e-6) {
  # λ ≈ 0 → use log transform
  extreme_accidents_nd$ACCDMG_trans <- log(extreme_accidents_nd$ACCDMG)
} else {
  # λ ≠ 0 → use power transform
  extreme_accidents_nd$ACCDMG_trans <- (extreme_accidents_nd$ACCDMG ^ lambda_opt - 1) / lambda_opt
}


# Build new model with transformed response
accdmg.lm1.trans <- lm(ACCDMG_trans ~ TEMP + TRNSPD + CARS + HEADEND1, 
                       data = extreme_accidents_nd)

# View summary
summary(accdmg.lm1.trans)

# Diagnostic plots for accdmg.lm1
par(mfrow = c(2, 2))  # Show 4 plots in one window
plot(accdmg.lm1.trans)
par(mfrow = c(1, 1))  # Reset layout

# Compute Cook's distance for all observations
cooks_d2 <- cooks.distance(accdmg.lm1.trans)
plot(cooks_d2)


weather <- lm(ACCDMG ~ WEATHER, data = extreme_accidents_nd)
plot(weather)
summary(weather)


# Make sure WEATHER is a categorical variable
extreme_accidents_nd$WEATHER <- as.factor(extreme_accidents_nd$WEATHER)

# Set Rain as the reference level (base case)
extreme_accidents_nd$WEATHER <- relevel(extreme_accidents_nd$WEATHER, ref = "3")#as we can see that weather 3 isnt even in coefficient of the linear model summary


# Build the linear model
accdmg_weather.lm <- lm(ACCDMG ~ WEATHER, data = extreme_accidents_nd)

# View model summary
summary(accdmg_weather.lm)


extreme_accidents_nd$TYPE <- as.factor(extreme_accidents_nd$TYPE)

# Build the model
accdmg.lm2 <- lm(ACCDMG ~ TYPE, data = extreme_accidents_nd)

# View summary
summary(accdmg.lm2)


extreme_accidents_nd$Derail <- ifelse(extreme_accidents_nd$TYPE == "1", 1, 0)

table(extreme_accidents_nd$Derail)


# Build the model
accdmg.lm3 <- lm(ACCDMG ~ Derail, data = extreme_accidents_nd)

# View the model summary
summary(accdmg.lm3)


accdmg.lm4 <- lm(ACCDMG ~ (Derail + TRNSPD + TONS + CARS + HEADEND1)^2, 
                 data = extreme_accidents_nd)

# View summary of full model
summary(accdmg.lm4)

# Backward stepwise regression based on AIC
accdmg.lm4.step <- step(accdmg.lm4, direction = "backward")

# View summary of reduced model
summary(accdmg.lm4.step)

anova(accdmg.lm4.step, accdmg.lm4)

AIC(accdmg.lm4)
AIC(accdmg.lm4.step)

# Create Freight dummy variable
extreme_accidents_nd$Freight <- ifelse(extreme_accidents_nd$TYPEQ == "1", 1, 0)

# Quick check
table(extreme_accidents_nd$Freight)

# Compute cutpoints
trnspd_median <- median(extreme_accidents_nd$TRNSPD, na.rm = TRUE)
car_cut <- 1

# Create categorical versions
extreme_accidents_nd$TRNSPD_cat <- ifelse(extreme_accidents_nd$TRNSPD > trnspd_median, "High Speed", "Low Speed")
extreme_accidents_nd$CARS_cat <- ifelse(extreme_accidents_nd$CARS > car_cut, "More Cars", "1 Car or Fewer")

extreme_accidents_nd$logACCDMG <- log(extreme_accidents_nd$ACCDMG)


library(ggplot2)

ggplot(extreme_accidents_nd, aes(x = TRNSPD_cat, y = logACCDMG, fill = CARS_cat)) +
  geom_boxplot() +
  labs(
    title = "Interaction: Train Speed and Number of Cars on log(Accident Damage)",
    x = "Train Speed Category",
    y = "log(Accident Damage)"
  ) +
  theme_minimal()


extreme_accidents_nd$Freight_cat <- ifelse(extreme_accidents_nd$Freight == 1, "Freight", "Other")

ggplot(extreme_accidents_nd, aes(x = TRNSPD_cat, y = logACCDMG, fill = Freight_cat)) +
  geom_boxplot() +
  labs(
    title = "Interaction: Train Speed and Freight Type on log(Accident Damage)",
    x = "Train Speed Category",
    y = "log(Accident Damage)"
  ) +
  theme_minimal()


extreme_accidents_nd$Derail_cat <- ifelse(extreme_accidents_nd$Derail == 1, "Derailment", "Other Accident")

ggplot(extreme_accidents_nd, aes(x = TRNSPD_cat, y = logACCDMG, fill = Derail_cat)) +
  geom_boxplot() +
  labs(
    title = "Interaction: Train Speed and Derailment on log(Accident Damage)",
    x = "Train Speed Category",
    y = "log(Accident Damage)"
  ) +
  theme_minimal()






