library(tidyverse)
data(diamonds)
set.seed(557)

# =======================================Filtering diamonds from 0.9 to 1.1 carat ===================================
diamonds_between_0.9_and_1.1 <- diamonds %>% 
  filter(carat >= 0.9, carat <= 1.1)

# Using the split function to create a list of prices by carat
carat_price_list_0.9_to_1.1 <- split(diamonds_between_0.9_and_1.1$price, 
                                     diamonds_between_0.9_and_1.1$carat)


# Creating a vector that stores the mean prices for each carat value
mean_prices_between_0.9_to_1.1 <- vector()
sd_prices_between_0.9_to_1.1   <- vector()



#====================================================================================================

# Creating diamonds_small and computing the standardized cost per carat
# Diamonds small is the list of diamonds between 0.9 and 1.1 carat
# We are also randomly selecting 23 observations from each carat group

diamonds_small <- diamonds %>% 
  filter(carat >= 0.9, carat <= 1.1) %>%
  group_by(carat) %>% 
  sample_n(23)

diamonds_small <- diamonds_small %>% 
  mutate(std_price = price / (100 * carat))

# Calculate mean and standard deviation of std_price by carat 
# Also creating a summary variable for storing the results
std_price_summary <- diamonds_small %>%
  group_by(carat) %>%
  summarise(
    mean_std_price = mean(std_price),
    sd_std_price = sd(std_price)
  )

# mean_of_0.99c_diamond = std_price_summary$mean_std_price[std_price_summary$carat == 0.99]
# sd_of_0.99c_diamond = std_price_summary$sd_std_price[std_price_summary$carat == 0.99]

# mean_of_1c_diamond = std_price_summary$mean_std_price[std_price_summary$carat == 1]
# sd_of_1c_diamond = std_price_summary$sd_std_price[std_price_summary$carat == 1]

for (item in names(carat_price_list_0.9_to_1.1)) {
  mean_prices_between_0.9_to_1.1[item] <- mean(carat_price_list_0.9_to_1.1[[item]])
  sd_prices_between_0.9_to_1.1[item]   <- sd(carat_price_list_0.9_to_1.1[[item]])
}

# Creating a data frame for storing the mean, standard deviation and carat values
mean_df <- data.frame(
  carat = as.numeric(names(mean_prices_between_0.9_to_1.1)),
  mean_price = as.numeric(mean_prices_between_0.9_to_1.1),
  sd_price = as.numeric(sd_prices_between_0.9_to_1.1)
)
print("========================================================================================")
print(mean_df)
print("========================================================================================")
print(diamonds_small)
print("========================================================================================")

mean_sd_of_standardized_diamond_data <- split(diamonds_small$std_price, diamonds_small$carat)

std_price_summary <- diamonds_small %>%
  group_by(carat) %>%
  summarise(
    mean_std_price = mean(std_price),
    sd_std_price = sd(std_price)
  ) %>%
  ungroup()  

# Print the data frame containing carat, mean standardized price, and standard deviation
print(std_price_summary, n = Inf)

#====================================================================================================

# Creating a list of standardized prices split by carat and then computing their mean
mean_price_in_standardized_list <- split(diamonds_small$std_price, diamonds_small$carat)
mean_price_vector <- vector()
for (item in names(mean_price_in_standardized_list)) {
  mean_price_vector[item] <- mean(mean_price_in_standardized_list[[item]])
}

mean_standardized_cost_df <- data.frame(
  carat = as.numeric(names(mean_price_vector)),
  standardized_cost_mean = as.numeric(mean_price_vector)
)

# Convert the list to a data frame using stack()
df_box <- stack(mean_price_in_standardized_list)
names(df_box) <- c("std_price", "carat")
df_box$carat <- as.numeric(as.character(df_box$carat))

#====================================================================================================

# Plot 1: Price vs Carat with mean price points in red
ggplot(diamonds_between_0.9_and_1.1, aes(x = carat, y = price)) +
  geom_point(alpha = 0.6) +
  geom_point(data = mean_df, aes(x = carat, y = mean_price),
             color = "red", shape = 95, size = 10) +
  labs(title = "Cost of Diamonds vs Carats",
       x = "Carats",
       y = "Price") +
  theme_classic()

# Plot 2: Standardized Price vs Carat with mean standardized price points in red
ggplot(diamonds_small, aes(x = carat, y = std_price)) +
  geom_point(alpha = 0.6) +
  geom_point(data = mean_standardized_cost_df, aes(x = carat, y = standardized_cost_mean),
             color = "red", shape = 95, size = 10) +
  labs(title = "Standardized Cost per Carat vs Carats",
       x = "Carats",
       y = "Standardized Price") +
  theme_classic()

# Plot 3: Boxplot of Standardized Price Distribution by Carat
ggplot(df_box, aes(x = factor(carat), y = std_price)) +
  geom_boxplot(
    fill = "skyblue",
    color = "darkblue",
    outlier.colour = "red",
    outlier.shape = 16,
    outlier.size = 2
  ) +
  labs(title = "Standardized Price Distribution by Carat",
       x = "Carat",
       y = "Standardized Price") +
  theme_classic()

ggplot(std_price_summary, aes(x=carat, y = mean_std_price)) +
    geom_point(alpha = 0.6) +
    geom_smooth(method = "lm", se = TRUE, color = "red") +
    labs(
        title = "Mean of the Standardized Rates vs Carat",
        x = "Carats",
        y = "Mean of standardized prices"
    ) +
    theme_classic()

ggplot(std_price_summary, aes(x=carat, y = sd_std_price)) +
    geom_point(alpha = 0.6) +
    geom_smooth(method = "lm", se = TRUE, color = "red") +
    labs(
        title = "Standard Deviation of Std. Cost vs Carat",
        x = "Carats",
        y = "Standard Deviation of standardized prices"
    ) +
    theme_classic()

# =================================================================================
# =================== Performing a t-test on 0.99c and 1c diamonds ================

t_test_result <- t.test(std_price ~ carat, 
                        data = diamonds_small, 
                        subset = carat %in% c(0.99, 1))
print(t_test_result)
print("=========================================================================")

#=============================Part - B Below=======================================
# Conducting a randomization test using the two samples (0.99 and 1 carat diamonds)
# Each sample has 23 observations.

# Filter the dataset for the two carat values of interest.
# Setting up the permutation test
rt_data <- diamonds_small %>% 
  filter(carat %in% c(0.99, 1))

# Compute the observed difference in mean standardized prices (group "1" minus group "0.99")
observed_diff <- with(rt_data, mean(std_price[carat == 1]) - mean(std_price[carat == 0.99]))
print("___________________Solution for Part B below________________________________________")
print("")
print("")
print(paste("Observed difference in mean standardized price (1 carat - 0.99 carat):", observed_diff))

# Set up parameters for the randomization test
n_iter <- 1000
rand_diffs <- numeric(n_iter)

# Perform the randomization test 1000 times
for (i in 1:n_iter) {
  # Randomly permute the carat labels
  permuted_labels <- sample(rt_data$carat)
  rt_data$permuted_carat <- permuted_labels
  
  # Calculate the difference in means for the permuted groups
  diff_perm <- with(rt_data, mean(std_price[permuted_carat == 1]) - mean(std_price[permuted_carat == 0.99]))
  rand_diffs[i] <- diff_perm
}
print("-------------------------------------------------")
print("Analyzing the Randomization test results below:")
print("-------------------------------------------------")
# Create a data frame for the randomization distribution
rand_df <- data.frame(diff = rand_diffs)

# Compute the two-sided p-value based on the absolute differences
p_value <- mean(abs(rand_diffs) >= abs(observed_diff))
print(paste("p-value from randomization test:", p_value))

# Conclusion based on significance level of 0.05
if(p_value < 0.05) {
  print("At alpha = 0.05, we reject the null hypothesis: there is a significant difference in standardized prices between 0.99 and 1 carat diamonds.")
} else {
  print("At alpha = 0.05, we fail to reject the null hypothesis: there is no significant difference in standardized prices between 0.99 and 1 carat diamonds.")
}

# Plot the randomization distribution with the observed difference marked
ggplot(rand_df, aes(x = diff)) +
  geom_histogram(binwidth = (max(rand_diffs) - min(rand_diffs))/30, fill = "skyblue", color = "black") +
  geom_vline(xintercept = observed_diff, color = "red", linetype = "dashed", size = 1.2) +
  labs(title = "Randomization Distribution of Difference in Mean Standardized Price",
       x = "Difference in Means (Carat 1 - Carat 0.99)",
       y = "Frequency") +
  theme_classic()


print("")
print("---------------Question 2 below : Bootstrapping------------------------")
print("")

# Extract the standardized prices for each group
group_099 <- rt_data %>% filter(carat == 0.99) %>% pull(std_price)
group_1   <- rt_data %>% filter(carat == 1)   %>% pull(std_price)

# Number of bootstrap iterations
n_boot <- 1000
boot_diffs <- numeric(n_boot)

# Bootstrapping: resample each group separately (with replacement) 
# and calculate the difference in sample means (group_1 - group_099)
for(i in 1:n_boot) {
  boot_sample_099 <- sample(group_099, size = length(group_099), replace = TRUE)
  boot_sample_1   <- sample(group_1, size = length(group_1), replace = TRUE)
  boot_diffs[i] <- mean(boot_sample_1) - mean(boot_sample_099)
}

boot_df <- data.frame(boot_diff = boot_diffs)

ggplot(boot_df, aes(x = boot_diff)) +
  geom_histogram(binwidth = (max(boot_diffs) - min(boot_diffs))/30,
                 fill = "skyblue", color = "black") +
  geom_vline(xintercept = quantile(boot_diffs, 0.025), color = "red", linetype = "dashed") +
  geom_vline(xintercept = quantile(boot_diffs, 0.975), color = "red", linetype = "dashed") +
  labs(title = "Bootstrap Distribution of Difference in Means",
       x = "Difference in Bootstrapped Means (Carat 1 - Carat 0.99)",
       y = "Frequency") +
  theme_classic()

# b. 95% Bootstrap Percentile Confidence Interval
percentile_ci <- quantile(boot_diffs, c(0.025, 0.975))
print("95% Bootstrap Percentile Confidence Interval:")
print(percentile_ci)

# Calculate standard error from the bootstrap distribution and create a 95% CI using normal approximation
boot_se <- sd(boot_diffs)
observed_diff <- mean(group_1) - mean(group_099)
ci_lower <- observed_diff - 1.96 * boot_se
ci_upper <- observed_diff + 1.96 * boot_se

print("Standard Error from bootstrap samples:")
print(boot_se)

print("95% Bootstrap Confidence Interval using Standard Error (Normal Approximation):")
print(c(ci_lower, ci_upper))

print("")
print("___________________Solution for Part C below________________________________________")
print("")
print("")

# Create dataset of all diamonds that are exactly 1 carat
diamonds_1 <- diamonds %>% 
  filter(carat == 1)

# Summarize the dataset
summary(diamonds_1)

print("")
print("_____________Numerical Summaries Below_______________________")
print("")
# Numerical summaries based on cut, color, and clarity

# Compute average price by cut, color, and clarity
price_by_cut <- diamonds_1 %>% group_by(cut) %>% summarise(mean_price = mean(price))
price_by_color <- diamonds_1 %>% group_by(color) %>% summarise(mean_price = mean(price))
price_by_clarity <- diamonds_1 %>% group_by(clarity) %>% summarise(mean_price = mean(price))

# Print the summaries
print(price_by_cut)
print(price_by_color)
print(price_by_clarity)


# Creating 3 plots to see price vs cut, color, and clarity

ggplot(diamonds_1, aes(x = cut, y = price)) +
  geom_boxplot(fill = "lightgreen", color = "darkgreen") +
  labs(title = "Price Distribution by Cut (1 Carat Diamonds)",
       x = "Cut",
       y = "Price") +
  theme_classic()


ggplot(diamonds_1, aes(x = color, y = price)) +
  geom_boxplot(fill = "lightblue", color = "darkblue") +
  labs(title = "Price Distribution by Color (1 Carat Diamonds)",
       x = "Color",
       y = "Price") +
  theme_classic()

ggplot(diamonds_1, aes(x = clarity, y = price)) +
  geom_boxplot(fill = "pink", color = "red") +
  labs(title = "Price Distribution by Clarity (1 Carat Diamonds)",
       x = "Clarity",
       y = "Price") +
  theme_classic()


# Next Part assessing relationship between carat and cut, 
# carat and color and cut and clarity


# Relationship between carat and cut
ggplot(diamonds_between_0.9_and_1.1, aes(x = factor(carat), fill = cut)) +
  geom_bar(position = "dodge") +
  labs(title = "Diamond Cut Distribution by Carat",
       x = "Carat",
       y = "Count") +
  theme_classic()

# Relationship between carat and color
ggplot(diamonds_between_0.9_and_1.1, aes(x = factor(carat), fill = color)) +
  geom_bar(position = "dodge") +
  labs(title = "Diamond Color Distribution by Carat",
       x = "Carat",
       y = "Count") +
  theme_classic()

# Relationship between carat and clarity
ggplot(diamonds_between_0.9_and_1.1, aes(x = factor(carat), fill = clarity)) +
  geom_bar(position = "dodge") +
  labs(title = "Diamond Clarity Distribution by Carat",
       x = "Carat",
       y = "Count") +
  theme_classic()

print("----------------------End------------------------------")
print("")

