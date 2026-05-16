# Final project - Data Mining
# A Statistical Analysis of Baseball Salaries and Performance in 1986

# read in the data
hitters_data = read.csv("C:/Users/nickg/Hitters1.csv")

# first few rows of data
head(hitters_data)

# structure of the data
str(hitters_data)

# check for missing values
summary(hitters_data)

# remove categorical values
hitters_data <- hitters_data[, !(colnames(hitters_data) %in% c("League","NewLeague", "Division"))]

# first few rows of data
head(hitters_data)

# get rid of na values
hitters_data <- na.omit(hitters_data)

# first few rows of data
head(hitters_data)

# summary of data
summary(hitters_data)

# box plot
boxplot(hitters_data$Salary ~ hitters_data$AtBat, main="Salary vs At Bats", xlab="At Bats", ylab="Salary")

# correlation matrix
cor_matrix <- cor(hitters_data[, sapply(hitters_data, is.numeric)])
library(ggplot2)
library(reshape2)
cor_melt <- melt(cor_matrix)
ggplot(cor_melt, aes(Var1, Var2, fill=value)) + 
  geom_tile() + 
  scale_fill_gradient2(low="red", high="green", mid="white", midpoint=0) + 
  theme_minimal() +
  labs(title="Correlation Matrix of Predictors")

# scatter plot
plot(hitters_data$HmRun, hitters_data$Salary, main="Home Runs vs Salary", xlab="Home Runs", ylab="Salary")


# Load the necessary library
library(tidyverse)

# Assuming your data is loaded into a data frame called hitters_data
# Run the multiple linear regression model
model <- lm(Salary ~ AtBat + HmRun + RBI + Years + CHmRun + PutOuts + Assists + Errors, data = hitters_data)

# View the summary of the model, which will include p-values, coefficients, etc.
summary(model)

# Create diagnostic plots
par(mfrow = c(2, 2))  # This sets up a 2x2 grid for four plots
plot(model)

# Install car package (only need to do this once)
install.packages("car")

# Load the package
library(car)

# Calculate VIF for the model
vif(model)

# Create diagnostic plots
par(mfrow = c(2, 2))  # Arrange 4 plots in a grid
png("diagnostic_plots.png", width = 800, height = 800)
plot(model)
dev.off()

# Load necessary libraries
library(tidyverse)

#######################3
ls()  # Lists all objects in your environment

# If you're loading a CSV file:
data <- read.csv("C:/Users/nickg/Hitters1.csv")

# If it's already loaded but not a dataframe:
data <- as.data.frame(data)


# Assuming your data is in a dataframe called 'data' with a model like this
model_main <- lm(Salary ~ AtBat + HmRun + RBI + Years + CHmRun + PutOuts + Errors, data = data)

# Add interaction terms
model_interactions <- lm(Salary ~ AtBat*HmRun + RBI*Years + CHmRun*HmRun + Errors*PutOuts, data = data)

# Compare models
summary(model_main)
summary(model_interactions)

# Check adjusted R-squared for both models
cat("Main Model Adj R2:", summary(model_main)$adj.r.squared, "\n")
cat("Interaction Model Adj R2:", summary(model_interactions)$adj.r.squared)

# Add interaction terms to the dataframe
data$Years_RBI <- data$Years * data$RBI
data$HmRun_CHmRun <- data$HmRun * data$CHmRun
data$Errors_PutOuts <- data$Errors * data$PutOuts
data$AtBat_HmRun <- data$AtBat * data$HmRun

# Verify the new columns are added
head(data)
# Updated model with interaction terms explicitly added
model_with_interactions <- lm(Salary ~ AtBat + HmRun + RBI + Years + CHmRun + PutOuts + Errors +
                                Years_RBI + HmRun_CHmRun + Errors_PutOuts + AtBat_HmRun,
                              data = data)

# Summary of the new model
summary(model_with_interactions)

library(ggplot2)

# Visualizing Years × RBI interaction
ggplot(data, aes(x = Years, y = RBI, color = Salary)) +
  geom_point() +
  labs(title = "Interaction Between Years and RBI on Salary", x = "Years", y = "RBI") +
  theme_minimal()

# Visualizing AtBat × HmRun interaction
ggplot(data, aes(x = AtBat, y = HmRun, color = Salary)) +
  geom_point() +
  labs(title = "Interaction Between AtBat and HmRun on Salary", x = "AtBat", y = "Home Runs") +
  theme_minimal()

par(mfrow = c(2, 2))  # Arrange plots in a 2x2 grid
plot(model_with_interactions)

# Apply transformations
data$Log_CHmRun <- log(data$CHmRun + 1)  # Log-transform career home runs
data$Sqrt_PutOuts <- sqrt(data$PutOuts) # Square-root transform putouts
data$Log_RBI <- log(data$RBI + 1)       # Log-transform RBI
# Fit a new model with transformations
model_transformed <- lm(Salary ~ AtBat + HmRun + Log_RBI + Years + Log_CHmRun + Sqrt_PutOuts + Errors, data = data)

# Compare models
summary(model_transformed)
summary(model_with_interactions)

# Assuming your dataset is called 'data'

# Create scatterplots for each predictor vs. Salary
library(ggplot2)

# AtBat vs. Salary
ggplot(data, aes(x = AtBat, y = Salary)) +
  geom_point(color = "blue", alpha = 0.6) +
  labs(title = "Scatterplot: AtBat vs. Salary", x = "AtBat", y = "Salary") +
  theme_minimal()

# HmRun vs. Salary
ggplot(data, aes(x = HmRun, y = Salary)) +
  geom_point(color = "red", alpha = 0.6) +
  labs(title = "Scatterplot: HmRun vs. Salary", x = "Home Runs", y = "Salary") +
  theme_minimal()

# RBI vs. Salary
ggplot(data, aes(x = RBI, y = Salary)) +
  geom_point(color = "green", alpha = 0.6) +
  labs(title = "Scatterplot: RBI vs. Salary", x = "RBI", y = "Salary") +
  theme_minimal()

# Years vs. Salary
ggplot(data, aes(x = Years, y = Salary)) +
  geom_point(color = "purple", alpha = 0.6) +
  labs(title = "Scatterplot: Years vs. Salary", x = "Years", y = "Salary") +
  theme_minimal()

# CHmRun vs. Salary
ggplot(data, aes(x = CHmRun, y = Salary)) +
  geom_point(color = "orange", alpha = 0.6) +
  labs(title = "Scatterplot: CHmRun vs. Salary", x = "Career Home Runs", y = "Salary") +
  theme_minimal()

# PutOuts vs. Salary
ggplot(data, aes(x = PutOuts, y = Salary)) +
  geom_point(color = "cyan", alpha = 0.6) +
  labs(title = "Scatterplot: PutOuts vs. Salary", x = "PutOuts", y = "Salary") +
  theme_minimal()

# Assists vs. Salary
ggplot(data, aes(x = Assists, y = Salary)) +
  geom_point(color = "brown", alpha = 0.6) +
  labs(title = "Scatterplot: Assists vs. Salary", x = "Assists", y = "Salary") +
  theme_minimal()

# Errors vs. Salary
ggplot(data, aes(x = Errors, y = Salary)) +
  geom_point(color = "pink", alpha = 0.6) +
  labs(title = "Scatterplot: Errors vs. Salary", x = "Errors", y = "Salary") +
  theme_minimal()

# Assuming your linear model is called 'model'

# Generate all diagnostic plots
par(mfrow = c(2, 2))  # Layout for 4 plots in one window
plot(model)



