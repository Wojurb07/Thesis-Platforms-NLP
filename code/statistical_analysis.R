########################## LOAD LIBRARIES #############################
library(tidyverse)
library(ggplot2)
library(pscl)
library(MASS)
library(boot)
library(broom)
library(car)
library(performance)
library(pROC)
library(ResourceSelection)
library(erer)
library(dplyr)      # For data manipulation
library(caret)      # For train-test split and model evaluation
library(car)
library(pscl)   # For zeroinfl models
library(ggplot2) # For visualization
library(ggcorrplot)
library(glmnet)
library(stargazer)
library(nonnest2)
########################## LOAD DATA ############################

data <- read.csv('/Users/wojtek/Documents/Master Thesis/MasterThesis/data/to_analysis.csv')
colnames(data) <- gsub("\\.", "_", colnames(data))
summary(data)
region_count <-data %>% count(HQ_REGION)
region_count
######################## DATA PREPARATION #######################
#################################################################
unique(data$HQ_REGION)
data <- data %>%
  mutate(GROWTH_STAGE = gsub(" ", "_", GROWTH_STAGE))
data <- data %>% filter(GROWTH_STAGE != "mature")
data <- data[!is.na(data$GROWTH_STAGE), ]
data <- data[!data$GROWTH_STAGE == "", ]
data$GROWTH_STAGE <- factor(data$GROWTH_STAGE)
data$HQ_Country <- factor(data$HQ_COUNTRY)
data$HQ_REGION <- factor(data$HQ_REGION)
data$label <- factor(data$label)
data$Operating_Status <- as.factor(data$Operating_Status)
data$North_America <- ifelse(data$HQ_REGION == "North America", 1, 0)
data$North_America <- factor(data$North_America)
columns_to_keep <- c("Total_Funding_USD_K", "GROWTH_STAGE", "EMPLOYEES_LATEST", "Operating_Status", "North_America", "TOTAL_ROUNDS_NUMBER", 
                     "YEARS", "distinctiveness", "label")
# Keep only specified columns
data <- data[, columns_to_keep]
# Rename columns
data <- data %>% rename(
  Growth_Stage = GROWTH_STAGE,
  Employees = EMPLOYEES_LATEST,
  Funding_Rounds = TOTAL_ROUNDS_NUMBER,
  Firm_Age = YEARS,
  Distinctiveness = distinctiveness,
  Network_Platform = label,
)

data_clean1 <- data[!is.na(data$Total_Funding_USD_K), ]
data_clean1 <- data_clean1[!is.na(data_clean1$Employees), ]
data_clean1$Total_Funding_USD_K <- as.numeric(data_clean1$Total_Funding_USD_K)
data_clean1$Firm_Age <- as.numeric(data_clean1$Firm_Age)
data_clean1$Funding_Rounds <- as.numeric(data_clean1$Funding_Rounds)
data_clean1$Distinctiveness <- as.numeric(data_clean1$Distinctiveness)
ggplot(data, aes(x = Total_Funding_USD_K)) + geom_histogram(binwidth = 1000) + labs(title = 'Total_Funding_USD_K Histogram')

boxplot(data$Total_Funding_USD_K, main = "Boxplot of Total Funding", horizontal = TRUE)
boxplot(data$Funding_Rounds, main = "Boxplot of Total Funding", horizontal = TRUE)

# Define a function to remove outliers using the IQR method
remove_outliers <- function(data, column_name) {
  Q1 <- quantile(data[[column_name]], 0.25, na.rm = TRUE)  # 25th percentile
  Q3 <- quantile(data[[column_name]], 0.75, na.rm = TRUE)  # 75th percentile
  IQR <- Q3 - Q1                                          # Interquartile range
  
  # Define lower and upper bounds
  lower_bound <- Q1 - 1.5 * IQR
  upper_bound <- Q3 + 1.5 * IQR
  
  # Filter the data
  cleaned_data <- data[data[[column_name]] <= upper_bound, ]
  return(cleaned_data)
}
remove_outliers_f <- function(data, column_name) {
  Q1 <- quantile(data[[column_name]], 0.25, na.rm = TRUE)  # 25th percentile
  Q3 <- quantile(data[[column_name]], 0.95, na.rm = TRUE)  # 75th percentile
  IQR <- Q3 - Q1                                          # Interquartile range
  
  # Define lower and upper bounds
  lower_bound <- Q1 - 1.5 * IQR
  upper_bound <- Q3 + 1.5 * IQR
  
  # Filter the data
  cleaned_data <- data[data[[column_name]] <= upper_bound, ]
  return(cleaned_data)
}
# Apply the function to your dataset and a specific column
data_clean1 <- remove_outliers_f(data_clean1, "Total_Funding_USD_K")
# data_clean1 <- remove_outliers(data_clean1, "Funding_Rounds")
########################## DATA SUMMARY #########################
ggplot(data_clean1, aes(x = Total_Funding_USD_K)) + geom_histogram(binwidth = 100) + labs(title = 'Total_Funding_USD_K Histogram')

# Basic summary for all variables
print("Basic Summary Statistics")
summary(data_clean1)

# Detailed summary for numeric and categorical variables separately
## Summary for numeric variables
# Summary for numeric variables
numeric_summary <- data_clean1 %>%
  select_if(is.numeric) %>%
  summarise(across(everything(), list(
    mean = ~mean(., na.rm = TRUE),
    median = ~median(., na.rm = TRUE),
    sd = ~sd(., na.rm = TRUE),
    min = ~min(., na.rm = TRUE),
    max = ~max(., na.rm = TRUE),
    missing = ~sum(is.na(.))
  )))
numeric_summary

# Perform value counts for each column
network_platform_counts <- data_clean1 %>% count(Network_Platform)
growth_stage_counts <- data_clean1 %>% count(Growth_Stage)
Operating_status_counts <- data_clean1 %>% count(Operating_Status)
North_America_counts <- data_clean1 %>% count(North_America)

combined_counts <- bind_rows(network_platform_counts, growth_stage_counts, North_America_counts, Operating_status_counts)
combined_counts
stargazer(data_clean1, title = 'Numerical summary of preprocessed variables.')
#################################################################
########################## DATA MODELS ##########################
#################################################################
stats_summary <- aggregate(Distinctiveness ~ `Network_Platform`, data = data_clean1, summary)
summary(data_clean1)
# Print the summary
print(stats_summary)

Distinctiveness_range <- seq(0.5, 1.8, length.out = 100)
Network_Platform_levels <- factor(c(0, 1), levels = c(0, 1))  # Set levels as factor levels

# Define a function to calculate mode for categorical variables
calculate_mode <- function(x) {
  ux <- unique(x)
  ux[which.max(tabulate(match(x, ux)))]
}

# Create the prediction data using expand.grid
predict_data <- expand.grid(
  Distinctiveness = mean(data_clean1$Distinctiveness),
  Growth_Stage = calculate_mode(data_clean1$Growth_Stage),            # Factor levels
  Network_Platform = Network_Platform_levels,                # Defined factor levels
  Firm_Age = mean(data_clean1$Firm_Age, na.rm = TRUE),      # Median for Firm_Age
  Employees = median(data_clean1$Employees, na.rm = TRUE),    # Median for Employees
  North_America = calculate_mode(data_clean1$North_America),          # Factor levels
  Operating_Status = calculate_mode(data_clean1$Operating_Status)     # Factor levels
)

# Check the resulting data frame structure
str(predict_data)

data_clean1$Growth_Stage <- relevel(factor(data_clean1$Growth_Stage), ref = "seed")
#############################################################################################################
############################################# Correlation ###################################################
#############################################################################################################

# Select only numeric columns from your data
numeric_data <- data_clean1 %>% 
  select_if(is.numeric)
data_clean1_numeric <- data_clean1 %>%
  mutate(across(where(is.factor), as.numeric))  # Convert factors to numeric

# Calculate the correlation matrix
correlation_matrix <- cor(data_clean1_numeric, use = 'pairwise.complete.obs')

# Plot the correlation matrix
ggcorrplot(correlation_matrix, 
           method = "square", 
           type = "lower", 
           lab = TRUE, 
           title = "Correlation Matrix")

stargazer(correlation_matrix, title="Correlation Matrix")
# Boxplot for visualization
boxplot(data_clean1$Total_Funding_USD_K, main = "Boxplot of Total Funding", horizontal = TRUE)
boxplot(data_clean1$Funding_Rounds, main = "Boxplot of Funding Rounds", horizontal = TRUE)
# Identify potential outliers
boxplot.stats(data_clean1$Total_Funding_USD_K)$out
summary(data_clean1)

stargazer(data_clean1, summary.stat = c("n","min", "mean", "median", "max", "sd"))

#############################################################################################################
########################## 1.H1.1 main effect of platform with network effects  on funding###################
#############################################################################################################
# Updated models with control variables North_America and Operating_Status
m1 <- zeroinfl(Total_Funding_USD_K ~ North_America + Operating_Status + Growth_Stage + Firm_Age + Employees, 
               data = data_clean1, dist = "negbin", link = 'logit')

m2 <- zeroinfl(Total_Funding_USD_K ~ North_America + Operating_Status + Growth_Stage + Firm_Age + Employees + Distinctiveness + I(Distinctiveness^2) + Network_Platform, 
               data = data_clean1, dist = "negbin", link = 'logit')

m3 <- zeroinfl(Total_Funding_USD_K ~ North_America + Operating_Status + Growth_Stage + Firm_Age + Employees + Distinctiveness + I(Distinctiveness^2) + Network_Platform + 
                 Network_Platform * Growth_Stage + Network_Platform * Distinctiveness + Network_Platform * I(Distinctiveness^2), 
               data = data_clean1, dist = "negbin", link = 'logit')

m4 <- hurdle(Total_Funding_USD_K ~ North_America + Operating_Status + Growth_Stage + Firm_Age + Employees, 
             data = data_clean1, dist = "negbin", link = 'logit')

m5 <- hurdle(Total_Funding_USD_K ~ North_America + Operating_Status + Growth_Stage + Firm_Age + Employees + Distinctiveness + I(Distinctiveness^2) + Network_Platform, 
             data = data_clean1, dist = "negbin", link = 'logit')

m6 <- hurdle(Total_Funding_USD_K ~ North_America + Operating_Status + Growth_Stage + Firm_Age + Employees + Distinctiveness + I(Distinctiveness^2) + Network_Platform + 
               Network_Platform * Growth_Stage + Network_Platform * Distinctiveness + Network_Platform * I(Distinctiveness^2), 
             data = data_clean1, dist = "negbin", link = 'logit')

m7 <- zeroinfl(Funding_Rounds ~ North_America + Operating_Status + Growth_Stage + Firm_Age + Employees, 
               data = data_clean1, dist = "negbin", link = 'logit')

m8 <- zeroinfl(Funding_Rounds ~ North_America + Operating_Status + Growth_Stage + Firm_Age + Employees + Distinctiveness + I(Distinctiveness^2) + Network_Platform, 
               data = data_clean1, dist = "negbin", link = 'logit')

m9 <- zeroinfl(Funding_Rounds ~ North_America + Operating_Status + Growth_Stage + Firm_Age + Employees + Distinctiveness + I(Distinctiveness^2) + Network_Platform + 
                 Network_Platform * Growth_Stage + Network_Platform * Distinctiveness + Network_Platform * I(Distinctiveness^2), 
               data = data_clean1, dist = "negbin", link = 'logit')

m10 <- hurdle(Funding_Rounds ~ North_America + Operating_Status + Growth_Stage + Firm_Age + Employees, 
              data = data_clean1, dist = "negbin", link = 'logit')

m11 <- hurdle(Funding_Rounds ~ North_America + Operating_Status + Growth_Stage + Firm_Age + Employees + Distinctiveness + I(Distinctiveness^2) + Network_Platform, 
              data = data_clean1, dist = "negbin", link = 'logit')

m12 <- hurdle(Funding_Rounds ~ North_America + Operating_Status + Growth_Stage + Firm_Age + Employees + Distinctiveness + I(Distinctiveness^2) + Network_Platform + 
                Network_Platform * Growth_Stage + Network_Platform * Distinctiveness + Network_Platform * I(Distinctiveness^2), 
              data = data_clean1, dist = "negbin", link = 'logit')

m13 <- glm.nb(Total_Funding_USD_K ~ North_America + Operating_Status +Growth_Stage + Firm_Age + Employees + Distinctiveness + I(Distinctiveness^2) + Network_Platform + Network_Platform * Growth_Stage + Network_Platform * Distinctiveness + Network_Platform * I(Distinctiveness^2), data = data_clean1,control = glm.control(maxit = 500))
m14 <- glm.nb(Funding_Rounds ~ North_America + Operating_Status +Growth_Stage + Firm_Age + Employees + Distinctiveness + I(Distinctiveness^2) + Network_Platform + Network_Platform * Growth_Stage + Network_Platform * Distinctiveness + Network_Platform * I(Distinctiveness^2), data = data_clean1,control = glm.control(maxit = 500))

summary(m1)
summary(m2)
summary(m3)
summary(m4)
summary(m5)
summary(m6)
summary(m7)
summary(m8)
summary(m9)
summary(m10)
summary(m11)
summary(m12)
summary(m13)
summary(m14)

vuongtest(m3, m13)
vuongtest(m9, m14)


# Count Model for Funding Rounds
stargazer(
  m1,
  m2,
  m3,
  m4,
  m5,
  m6,
  m7,
  m8,
  m9,
  m10,
  m11,
  m12,
  title = "Count models.",
  align = TRUE,
  type="latex",
  dep.var.labels=c("Total_Funding_USD_K", "Funding Rounds"),
  zero.component = FALSE,
  font.size = "tiny"
)
stargazer(
  m1,
  m2,
  m3,
  m4,
  m5,
  m6,
  m7,
  m8,
  m9,
  m10,
  m11,
  m12,
  title = "Count models.",
  align = TRUE,
  type="latex",
  dep.var.labels=c("Total_Funding_USD_K", "Funding Rounds"),
  zero.component = TRUE,
  font.size = "tiny"
)

# Step 4: Make Predictions for Total Funding for Each Model
predict_funding <- function(model, data, model_name) {
  data$predicted <- predict(model, newdata = data, type = "response")
  data$model <- model_name
  return(data)
}
summary(m2)
predictions <- predict_funding(m2, predict_data, "Model 2")

mean_funding_by_Network_Platform <- predictions %>%
  group_by(Network_Platform) %>%
  summarise(mean_total_funding = mean(predicted, na.rm = TRUE))


# Step 5: Visualize Mean Predicted Total Funding by Model and Network_Platform
ggplot(mean_funding_by_Network_Platform, aes(x = Network_Platform, y = mean_total_funding, fill = Network_Platform)) +
  geom_point(size = 4, position = position_dodge(width = 0.5)) +  # Use points instead of bars
  labs(title = "Mean Predicted Total Funding (USD K) by Platform (Network_Platform)",
       x = "Platform",
       y = "Mean Predicted Total Funding (USD K)")+
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
############################# ############################# ############################# #############################
########################## H1.2 main effect of platform with network effects total rounds #############################
############################# ############################# ############################# #############################

summary(m7)
# Step 4: Make Predictions for Total Funding for Each Model
predict_rounds <- function(model, data, model_name) {
  data$predicted <- predict(model, newdata = data, type = "response")
  data$model <- model_name
  return(data)
}
predictions <- predict_rounds(m9, predict_data, " ")

# Calculate the mean predicted funding by model and Network_Platform
mean_predicted_rounds <- predictions %>%
  group_by(model, Network_Platform) %>%
  summarise(mean_total_rounds = mean(predicted, na.rm = TRUE), .groups = "drop")

# Step 5: Visualize Mean Predicted Total Funding by Model and Network_Platform
ggplot(mean_predicted_rounds, aes(x = Network_Platform, y = mean_total_rounds)) +
  geom_point(size = 4, position = position_dodge(width = 0.5)) +  # Use points instead of bars
  labs(title = "Mean Predicted Funding_Rounds by Platform (Network_Platform)",
       x = "Model",
       y = "Mean Predicted Funding_Rounds") +
  ylim(0, 2.5) +  # Set y-axis limits from 0 to 3
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

##########################################################################
####### H2.1 interaction of platform with growth stage on total funding ########
#########################################################################
summary(m3)
# Define Distinctiveness values
# Create prediction data with a sequence for Distinctiveness
predict_data <- expand.grid(
  Distinctiveness = seq(min(data_clean1$Distinctiveness, na.rm = TRUE),
                        max(data_clean1$Distinctiveness, na.rm = TRUE),
                        length.out = 100),  # Adjust granularity as needed
  Growth_Stage = levels(data_clean1$Growth_Stage),
  Network_Platform = Network_Platform_levels,  # Technology (0) and Network (1)
  Firm_Age = mean(data_clean1$Firm_Age, na.rm = TRUE),
  Employees = mean(data_clean1$Employees, na.rm = TRUE),
  North_America = calculate_mode(data_clean1$North_America),
  Operating_Status = calculate_mode(data_clean1$Operating_Status)
)

# Predict funding
predict_data$predicted_funding <- predict(m3, newdata = predict_data, type = "response")

# Aggregate predictions by Growth_Stage and Network_Platform
aggregated_data <- predict_data %>%
  group_by(Growth_Stage, Network_Platform) %>%
  summarize(mean_funding = mean(predicted_funding, na.rm = TRUE), .groups = "drop")

# Convert Network_Platform to a labeled factor for visualization
aggregated_data$Network_Platform <- factor(
  aggregated_data$Network_Platform,
  levels = c(0, 1),
  labels = c("Technology", "Network")
)

# Line plot for aggregated results
ggplot(aggregated_data, aes(x = Growth_Stage, 
                            y = mean_funding, 
                            color = Network_Platform, 
                            group = Network_Platform)) +
  geom_line(size = 1.2) +
  geom_point(size = 3) +
  labs(
    title = "Average Predicted Funding by Growth Stage and Platform Type",
    x = "Growth Stage",
    y = "Mean Predicted Funding (USD K)",
    color = "Platform Type"
  ) +
  scale_color_manual(values = c("blue", "red")) +
  theme_minimal()

##########################################################################
####### H3 interaction of platform with Distinctiveness on total funding ########
#########################################################################
# Create the prediction data using expand.grid
predict_data <- expand.grid(
  Distinctiveness = Distinctiveness_range,
  Growth_Stage = levels(data_clean1$Growth_Stage),           
  Network_Platform = Network_Platform_levels,                
  Firm_Age = median(data_clean1$Firm_Age, na.rm = TRUE),      
  Employees = median(data_clean1$Employees, na.rm = TRUE),    
  North_America = levels(data_clean1$North_America),          
  Operating_Status = levels(data_clean1$Operating_Status) 
)

# Calculate predicted funding for all combinations
predict_data$predicted_funding <- predict(m3, newdata = predict_data, type = "response")
mean_predictions <- aggregate(predicted_funding ~ Distinctiveness * Network_Platform, data = predict_data, FUN = mean)
# Step 5: Visualize Predicted Total Funding by Network_Platform and Distinctiveness
ggplot(mean_predictions, aes(x = Distinctiveness, y = predicted_funding, color = factor(Network_Platform, labels = c("Technology", "Network")))) +
  geom_line(size = 1) +
  labs(
    title = "Mean Predicted Total Funding by Distinctiveness and Platform",
    x = "Distinctiveness",
    y = "Mean Predicted Total Funding (USD K)",
    color = "Platform"
  ) +
  theme_minimal() +
  scale_color_manual(values = c("Technology" = "blue", "Network" = "red"))