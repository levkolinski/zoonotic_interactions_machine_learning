############################################################
# LASSO MACHINE LEARNING: Identifying Predictors of 
# Influenza-like Illness (ILI) or Severe Acute Respiratory Illness (SARI)
############################################################

# --- 1. Load Required Libraries ---
library(glmnet)      # For LASSO and elastic net regression
library(tidyverse)   # For data manipulation and visualization
library(here)        # For file path management
library(broom)       # For tidying model outputs
library(brms)        # (Optional) For Bayesian models

# --- 2. Load Data ---
source(here("loading_data_for_ml.R"))  # Loads merged_df

# --- 3. Identify Rare Animal Interaction Columns (<10 total) ---
sums <- merged_df |> 
  select(pet_dogs:dead_goats_sheep) |> 
  summarise_all(sum)

cols_to_remove <- colnames(sums)[sums < 10]

# --- 4. Prepare Dataframes for Each Outcome (ILI, SARI, ILI or SARI) ---

# 4a. ILI model dataframe
df_ILI <- merged_df |> 
  select(c(ILI, age, village, gender, commercial_goods, house_sol, pet_dogs:dead_goats_sheep)) |> 
  na.omit() |> 
  mutate(
    village_Mandena = ifelse(village == "Mandena", 1L, 0L),
    village_Sarahandrano = ifelse(village == "Sarahandrano", 1L, 0L),
    village_Andatsakala_Ampandrana = ifelse(grepl("Andatsakala|Ampandrana", village), 1L, 0L),
    gender_male = ifelse(gender == "Male", 1L, 0L)
  ) |> 
  select(-village, -gender, -one_of(cols_to_remove))

# 4b. SARI model dataframe
df_SARI <- merged_df |> 
  select(c(SARI, age, village, gender, commercial_goods, house_sol, pet_dogs:dead_goats_sheep)) |> 
  na.omit() |> 
  mutate(
    village_Mandena = ifelse(village == "Mandena", 1L, 0L),
    village_Sarahandrano = ifelse(village == "Sarahandrano", 1L, 0L),
    village_Andatsakala_Ampandrana = ifelse(grepl("Andatsakala|Ampandrana", village), 1L, 0L),
    gender_male = ifelse(gender == "Male", 1L, 0L)
  ) |> 
  select(-village, -gender, -one_of(cols_to_remove))

# 4c. Combined ILI or SARI dataframe
df_ILI_or_SARI <- merged_df |> 
  select(c(ILI, SARI, age, village, gender, commercial_goods, house_sol, pet_dogs:dead_goats_sheep)) |> 
  na.omit() |> 
  mutate(
    ILI_or_SARI = ifelse(ILI == 1L | SARI == 1L, 1L, 0L),
    village_Mandena = ifelse(village == "Mandena", 1L, 0L),
    village_Sarahandrano = ifelse(village == "Sarahandrano", 1L, 0L),
    village_Andatsakala_Ampandrana = ifelse(grepl("Andatsakala|Ampandrana", village), 1L, 0L),
    gender_male = ifelse(gender == "Male", 1L, 0L)
  ) |> 
  select(-c(ILI, SARI, village, gender), -one_of(cols_to_remove))

# --- 5. Define Predictors and Response Variables ---
predictor_cols_ILI_or_SARI <- setdiff(names(df_ILI_or_SARI), "ILI_or_SARI")
y_ILI_or_SARI <- df_ILI_or_SARI$ILI_or_SARI
X_ILI_or_SARI <- data.matrix(df_ILI_or_SARI[, predictor_cols_ILI_or_SARI])

# --- 6. Cross-Validated LASSO Regression ---
cv_model_ILI_or_SARI <- cv.glmnet(
  X_ILI_or_SARI, y_ILI_or_SARI,
  alpha = 1,                # LASSO (L1 penalty)
  family = "binomial"       # Binary logistic model
)

best_lambda_ILI_or_SARI <- cv_model_ILI_or_SARI$lambda.min
print(best_lambda_ILI_or_SARI)

# Plot cross-validation error vs lambda
plot(cv_model_ILI_or_SARI)

# --- 7. Bootstrap Stability Selection ---
set.seed(123)
n <- nrow(X_ILI_or_SARI)
B <- 1000  # Number of bootstrap iterations

coeff_support_ILI_or_SARI <- matrix(0, ncol = ncol(X_ILI_or_SARI), nrow = B)

for (i in 1:B) {
  idx <- sample(1:n, n, replace = TRUE)
  bootstrap_model <- glmnet(
    X_ILI_or_SARI[idx,],
    y_ILI_or_SARI[idx],
    alpha = 1,
    family = "binomial",
    lambda = best_lambda_ILI_or_SARI
  )
  coefficients <- coef(bootstrap_model)[-1]
  coeff_support_ILI_or_SARI[i, ] <- as.numeric(coefficients != 0)
  print(paste("Bootstrap iteration:", i))
}

# Proportion of times each predictor was selected (support)
support_ILI_or_SARI <- colMeans(coeff_support_ILI_or_SARI)
support_df_ILI_or_SARI <- data.frame(variable = colnames(X_ILI_or_SARI),
                                     support = support_ILI_or_SARI)

# --- 8. Final Model and Coefficient Extraction ---
lasso.fit_ILI_or_SARI <- glmnet(
  x = X_ILI_or_SARI, y = y_ILI_or_SARI,
  family = "binomial",
  lambda = best_lambda_ILI_or_SARI,
  alpha = 1
)

coefs_ILI_or_SARI <- coef(lasso.fit_ILI_or_SARI) |> 
  as.matrix() |> as.data.frame() |> 
  tibble::rownames_to_column("Predictor")  |> 
  rename(coefficient = 2) |> 
  mutate(OR = exp(coefficient))  # Convert log-odds to odds ratios

# Merge with support data
coefs_with_support_ILI_or_SARI <- merge(
  coefs_ILI_or_SARI,
  support_df_ILI_or_SARI,
  by.x = "Predictor",
  by.y = "variable",
  all.x = TRUE
)

# Filter for stable and nonzero predictors
coefs_with_support_ILI_or_SARI <- coefs_with_support_ILI_or_SARI |> 
  filter(coefficient != 0, support > 0.6) |> 
  arrange(desc(OR))

# --- 9. Visualization of Stable Predictors ---
coefs_with_support_ILI_or_SARI$Predictor <- factor(
  coefs_with_support_ILI_or_SARI$Predictor,
  levels = coefs_with_support_ILI_or_SARI$Predictor
)

ggplot(coefs_with_support_ILI_or_SARI, aes(y = Predictor, x = OR, color = sign(coefficient))) +
  geom_pointrange(aes(xmin = OR, xmax = OR), fill = "white", show.legend = FALSE) +
  geom_vline(xintercept = 1, linetype = 2) +
  theme_minimal() +
  ylab("Predictor") +
  xlab("Odds Ratio") +
  ggtitle("Stable Predictors of ILI or SARI Symptoms")

