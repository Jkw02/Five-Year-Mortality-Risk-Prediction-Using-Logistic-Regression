
# setwd(" ")


# Install packages (delete # to run if not already installed)
install.packages("haven")
install.packages("tidyverse")
install.packages("ggplot2")
install.packages("broom")
install.packages("pROC")
install.packages("ResourceSelection")


# Load packages
library(haven)              # for reading .dta files
library(tidyverse)          # for data manipulation
library(ggplot2)            # for bar plots
library(broom)              # to exponentiate output for logistic regression
library(pROC)               # for creating ROC curves
library(ResourceSelection)  # for Hosmer-Lemeshow test


## Open the dataset
data <- read_dta("Prediction-data.dta")


## Explore the data
#View(data)

summary(data)

table(data$dead)                    # for raw figures
prop.table(table(data$dead)) * 100  # for percentages

table(data$sex)                     # for raw figures
prop.table(table(data$sex)) * 100   # for percentages

summary(data$age)


## Create distribution plots

# Age by dead
boxplot(age ~ as_factor(dead), data = data,
        xlab = "Dead", ylab = "Age",
        main = "Boxplot of Age by Death Status")

# SBP by dead
boxplot(sbp ~ as_factor(dead), data = data,
        xlab = "Dead", ylab = "Age",
        main = "Boxplot of SBP by Death Status")

# BMI by dead
boxplot(bmi ~ as_factor(dead), data = data,
        xlab = "Dead", ylab = "Age",
        main = "Boxplot of BMI by Death Status")

# BMI by dead
boxplot(bmi ~ as_factor(dead), data = data,
        xlab = "Dead", ylab = "Age",
        main = "Boxplot of BMI by Death Status")

# Death Status by Sex
counts <- prop.table(table(as_factor(data$dead), as_factor(data$sex))) * 100
bar_positions <- barplot(counts, beside = TRUE, 
                         legend = FALSE,
                         ylab = "Percentage",
                         main = "Bar Chart of Dead by Sex")
axis(1, at = colMeans(bar_positions), labels = levels(as_factor(data$sex)))
axis(1, at = bar_positions, labels = rep(levels(as_factor(data$dead)), length(levels(as_factor(data$sex)))), tick = FALSE, line = 1)



## Set seed to make results reproducible
set.seed(327489)  # Note: using the same seed used here as stata will not give the same results

## Randomly shuffle and split data into two equal halves (S = 0/1)
data <- data %>%
  mutate(rvar = runif(n())) %>%                   # Generate a random var `rvar` (random no. between 0-1)
  arrange(rvar) %>%                               # Sort by `rvar` to shuffle the rows
  mutate(S = if_else(row_number() > 1000, 1, 0))  # Create `S` var -> assign 1 for rows after the first 1000


## Fit the logistic regression model on training data (S == 0)
model <- glm(dead ~ age + as_factor(sex) + sbp + bmi, data = data %>% filter(S == 0), family = binomial())
tidy_model <- tidy(model, exponentiate = TRUE, conf.int = TRUE)
print(tidy_model)


## Predict the linear predictor (log-odds) for all individuals
data$m2lp <- predict(model, newdata = data, type = "link")

## Predict the probabilities (i.e., risk) for all individuals
data$m2pr <- predict(model, newdata = data, type = "response")

## Summarise predicted probabilities by the variable 'dead'
data %>% 
  group_by(dead) %>% 
  summarise(mean_prob = mean(m2pr, na.rm = TRUE),
            sd_prob   = sd(m2pr, na.rm = TRUE),
            min_prob  = min(m2pr, na.rm = TRUE),
            max_prob  = max(m2pr, na.rm = TRUE))

## Create a boxplot of predicted probabilities by the 'dead' variable
boxplot(m2pr ~ as_factor(dead), data = data,
        xlab = "Death Status", ylab = "Predicted Probabilities",
        main = "Boxplot of Predicted Probabilities by Death Status")


## ROC curves

# ROC curve for S == 0
roc_0 <- roc(data$dead[data$S == 0], data$m2pr[data$S == 0])
# Plot ROC curve with truncated x-axis for specificity
plot(roc_0, main = "ROC Curve for S=0", print.thres = TRUE, print.auc = TRUE, 
     xlim = c(0, 1), ylim = c(0, 1), )  # Truncate the x and y-axes between 0 and 1

# ROC curve for S == 1
roc_1 <- roc(data$dead[data$S == 1], data$m2pr[data$S == 1])
plot(roc_1, main = "ROC Curve for S=1", print.thres = TRUE, print.auc = TRUE,
     xlim = c(0, 1), ylim = c(0, 1), )  # Truncate the x and y-axes between 0 and 1


## Optional: combine into single plot
# Plot ROC curve for S == 0
plot(roc_0, main = "ROC Curves for S=0 and S=1", 
     xlab = "1 - Specificity", ylab = "Sensitivity", 
     col = "blue", print.auc = TRUE, 
     xlim = c(0, 1), ylim = c(0, 1), print.auc.y = 0.4)
# Add the ROC curve for S == 1 to the same plot
plot(roc_1, col = "red", add = TRUE, print.auc = TRUE,
     print.auc.y = 0.3)
# Add a legend
legend("bottomright", legend = c("S = 0", "S = 1"), 
       col = c("blue", "red"), lwd = 2)


## Goodness of fit - Hosmer-Lemeshow test

# Perform Hosmer-Lemeshow test for S == 0
hl_data_0 <- na.omit(data.frame(dead = data$dead[data$S == 0], fitted_values = data$m2pr[data$S == 0]))
hl_test_0 <- hoslem.test(hl_data_0$dead, hl_data_0$fitted_values, g = 10)
print(hl_test_0)

# Tabulate observed vs expected counts by deciles for S == 0
hl_table_S0 <- data %>%
  filter(S == 0) %>%
  mutate(decile = ntile(m2pr, 10)) %>%     # Create decile groups
  group_by(decile) %>%
  summarise(
    observed_0 = sum(dead == 0),
    observed_1 = sum(dead == 1),
    expected_0 = sum(1 - m2pr),
    expected_1 = sum(m2pr),
    total_observed = observed_0 + observed_1,
    total_expected = expected_0 + expected_1
  )
print("Hosmer-Lemeshow Table for S = 0")
print(hl_table_S0)


# Perform Hosmer-Lemeshow test for S == 1
hl_data_1 <- na.omit(data.frame(dead = data$dead[data$S == 1], fitted_values = data$m2pr[data$S == 1]))
hl_test_1 <- hoslem.test(hl_data_1$dead, hl_data_1$fitted_values, g = 10)
print(hl_test_1)

# Tabulate observed vs expected counts by deciles for S == 1
hl_table_S1 <- data %>%
  filter(S == 1) %>%
  mutate(decile = ntile(m2pr, 10)) %>%     # Create decile groups
  group_by(decile) %>%
  summarise(
    observed_0 = sum(dead == 0),
    observed_1 = sum(dead == 1),
    expected_0 = sum(1 - m2pr),
    expected_1 = sum(m2pr),
    total_observed = observed_0 + observed_1,
    total_expected = expected_0 + expected_1
  )
print("Hosmer-Lemeshow Table for S = 1")
print(hl_table_S1)


## Create cut variables for S==0 and S==1 separately (10 levels: 0 to 9)
data <- data %>%
  mutate(
    m2prg0 = if_else(S == 0, 
                     as.integer(cut(m2pr, breaks = quantile(m2pr[S == 0], probs = seq(0, 1, by = 0.1)), 
                                    include.lowest = TRUE, labels = FALSE)) - 1, 
                     NA_integer_),
    m2prg1 = if_else(S == 1, 
                     as.integer(cut(m2pr, breaks = quantile(m2pr[S == 1], probs = seq(0, 1, by = 0.1)), 
                                    include.lowest = TRUE, labels = FALSE)) - 1, 
                     NA_integer_)
  )


## Graph the sums of predicted probabilities and actual outcomes

# Summarise and reshape data for S == 0 (for plotting)
data_s0 <- data %>%
  filter(S == 0) %>%
  group_by(m2prg0) %>%
  summarise(
    sum_m2pr = sum(m2pr),
    sum_dead = sum(dead)
  ) %>%
  pivot_longer(cols = c(sum_m2pr, sum_dead), names_to = "variable", values_to = "value")

# Bar plot for S == 0
ggplot(data_s0, aes(x = factor(m2prg0), y = value, fill = variable)) +
  geom_bar(stat = "identity", position = position_dodge()) +
  scale_fill_manual(
    values = c("sum_m2pr" = "blue", "sum_dead" = "red")) +
  labs(x = "Predicted Probability Groups (S=0)", y = "Sum",
    title = "Sum of Predicted Probabilities and Dead (S=0)", fill = "") +
  theme_minimal()

# Summarise and reshape data for S == 1 (for plotting)
data_s1 <- data %>%
  filter(S == 1) %>%
  group_by(m2prg1) %>%
  summarise(
    sum_m2pr = sum(m2pr),
    sum_dead = sum(dead)
  ) %>%
  pivot_longer(cols = c(sum_m2pr, sum_dead), names_to = "variable", values_to = "value")

# Bar plot for S == 1
ggplot(data_s1, aes(x = factor(m2prg1), y = value, fill = variable)) +
  geom_bar(stat = "identity", position = position_dodge()) +
  scale_fill_manual(
    values = c("sum_m2pr" = "blue", "sum_dead" = "red")) +
  labs(x = "Predicted Probability Groups (S=0)", y = "Sum",
       title = "Sum of Predicted Probabilities and Dead (S=1)", fill = "") +
  theme_minimal()


# Initialise a data frame to store the results
auc_data <- data.frame(run = integer(), auc0 = numeric(), auc1 = numeric())

# Set the number of iterations
n_iterations <- 10

for (i in 1:n_iterations) {
  
  # Step 1: Remove the S and m2pr variables (if they already exist)
  data$S <- NULL
  data$m2pr <- NULL
  
  # Step 2: Randomly split the data (replicate the steps from before)
  data$rvar <- runif(nrow(data))
  data <- data[order(data$rvar), ]
  data$S <- 0
  data$S[data$rvar > data$rvar[1000]] <- 1
  
  # Step 3: Fit the model in the training data (S == 0)
  model <- glm(dead ~ age + factor(sex) + sbp + bmi, data = data %>% filter(S == 0), family = binomial())
  
  # Step 4: Predict the probabilities for all individuals
  data$m2pr <- predict(model, newdata = data, type = "response")
  
  # Step 5: Calculate AUC for S == 0
  roc_0 <- roc(data$dead[data$S == 0], data$m2pr[data$S == 0])
  auc0 <- auc(roc_0)
  
  # Step 6: Calculate AUC for S == 1
  roc_1 <- roc(data$dead[data$S == 1], data$m2pr[data$S == 1])
  auc1 <- auc(roc_1)
  
  # Step 7: Store the results in the data frame
  auc_data <- rbind(auc_data, data.frame(run = i, auc0 = auc0, auc1 = auc1))
}

# Save the AUC data to a CSV file
write.csv(auc_data, "auc_data.csv", row.names = FALSE)
