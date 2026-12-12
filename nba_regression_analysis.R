#***********************************************************************************
# Algorithmic Thinking for Data Analysis
# 
# author: Ankur AHIR
# 
#
#***********************************************************************************


#  Unified Thesis:
#   "Do pre-game stats like RAPTOR ratings, score predictions, and Elo probabilities 
#       help us understand who will win and how close the game will be?"

#  "Can we predict NBA game results using stats from before the game starts?"

#***********************************************************************************

library(ggplot2)
library(dplyr)
library(car)  # For VIF
library(lmtest)  # For RESET, BP, and White tests

# Data file 
game_data <- read.csv("data/nba_elo_2020.csv")  # run from the project folder

head(game_data)  # To View the first few rows ( To check few rows )



# -------------------------
# Data Cleaning and Transformation
# -------------------------
game_data <- game_data %>%
  mutate(
    score_diff = abs(score1 - score2),
    win1 = ifelse(score1 > score2, 1, 0),
    # 1. RAPTOR difference (for T-test)
    # Is the mean of score_diff significantly different between "Strong vs. Weak" games and "Even" games?
      
    raptor_diff = raptor1_pre - raptor2_pre,
    # strength_cat_raptor is a categorical variable that defines two groups:
    
    #         Group 1: "Strong vs. Weak"
    
    #         Group 2: "Even"
    
    strength_cat_raptor = case_when(
      abs(raptor_diff) >= 5 ~ "Strong vs. Weak",
      abs(raptor_diff) < 5 ~ "Even",
      TRUE ~ NA_character_
    ),
#********************   
    
    # 2. Score margin (for Chi-squared)
    # Do bigger score differences usually mean one team clearly wins? 
    
    score_margin = score1 - score2,
    strength_cat_margin = case_when(
      abs(score_margin) >= 15 ~ "Strong Win",
      abs(score_margin) < 15 ~ "Close",
      TRUE ~ NA_character_
    ),
 
#*******************
    # 3. Elo probability difference (for ANOVA)
    # Do Elo win probabilities match with RAPTOR ratings (i.e., both show the same teams are stronger)? 
    prob_diff = elo_prob1 - elo_prob2,
    strength_cat_prob = case_when(
      abs(prob_diff) >= 0.3 ~ "Favored",
      abs(prob_diff) < 0.3 ~ "Even",
      TRUE ~ NA_character_
    )
  ) %>%
  
  # Removes rows with missing values in key columns to avoid errors in analysis.
  filter(!is.na(score1) & !is.na(score2) & !is.na(strength_cat_raptor) & 
           !is.na(strength_cat_margin) & !is.na(strength_cat_prob))

# Checking unique values for each category
print("Unique values in strength_cat_raptor:"); print(table(game_data$strength_cat_raptor))
print("Unique values in strength_cat_margin:"); print(table(game_data$strength_cat_margin))
print("Unique values in strength_cat_prob:"); print(table(game_data$strength_cat_prob))

# -------------------------
# Statistical Tests with Separate Parameters
# -------------------------

# 1. T-test: Score Difference by RAPTOR Strength
cat("\nT-test: Score Difference by RAPTOR Strength\n")
t_test_result <- t.test(score_diff ~ strength_cat_raptor, data = game_data)
# Compares mean score_diff between "Strong vs. Weak" and "Even" games.
print(t_test_result)


#*********
# 2. Chi-squared: Score Margin Strength vs. Win Outcome
cat("\nChi-squared: Score Margin Strength vs. Win Outcome\n")
chi_table <- table(game_data$strength_cat_margin, game_data$win1)
#Tests independence between strength_cat_margin (win size) and win1 (team 1 win).
chi_test_result <- chisq.test(chi_table)
print(chi_test_result)


#*********
# 3. ANOVA: RAPTOR1_pre by Elo Probability Strength
cat("\nANOVA: RAPTOR1_pre by Elo Probability Strength\n")
anova_result <- aov(raptor1_pre ~ strength_cat_prob, data = game_data)
# It will Tests if the mean RAPTOR rating of team 1 is different in:
   #"Favored" games and "Even" games
print(summary(anova_result))


# -------------------------
# 1.T-test, 2.Chi-squared, & 3.ANOVA test result Interpretation:
# -------------------------

  # 1.T-test result Interpretation:

       #p-value = 0.3962

         # Means:
           #  "Even" games: 13.25
           #  "Strong vs. Weak" games: 11.42

       # 95% CI for difference in means: [-2.69, 6.35]

       # There is no statistically significant difference in average score difference  .. 
       #   between “Strong vs. Weak” and “Even” games (p = 0.3962 > 0.05).
       # This suggests that having a large RAPTOR rating difference does not necessarily lead....
       #   to bigger score margins.

#----------

  # 2.Chi-squared result Interpretation:  

       # p-value = 0.2651

       # The chi-squared test shows no significant association between win margin size and ...
       #   the actual win outcome (p = 0.2651 > 0.05).
       # In other words, large score margins do not significantly predict if team 1 won or not, ... 
       #   at least not strongly enough in this data.
      
#----------

 # 3.ANOVA result Interpretation:

       # p-value = 5.49e-08 (highly significant)

       # F-statistic = 30.91

       # There is a highly significant difference in average RAPTOR ratings between teams ....
       #   classified as “Favored” and those in “Even” games (p < 0.001).
       # This supports the idea that Elo and RAPTOR ratings agree in identifying which teams are stronger.


# -------------------------
# Regression Analysis - Model Building
# -------------------------

# Base Model: 
# modeling the score difference using:
    # 1. strength_cat_raptor (categorical predictor)
    # 2. elo_prob1 (numeric predictor: probability of team 1 winning)
  
base_model <- lm(score_diff ~ strength_cat_raptor + elo_prob1, data = game_data)
#cat("\nBase Model Summary:\n")
print(summary(base_model))

# Add raptor1_pre to the model (adding(team 1's RAPTOR rating) to check if it improves the model.)
full_model <- lm(score_diff ~ strength_cat_raptor + elo_prob1 + raptor1_pre, data = game_data)
cat("\nFull Model Summary:\n")
print(summary(full_model))

# Compare models using R-squared and Adjusted R-squared
cat("\nModel Comparison:\n")
cat("Base Model Adjusted R-squared:", summary(base_model)$adj.r.squared, "\n")
cat("Full Model Adjusted R-squared:", summary(full_model)$adj.r.squared, "\n")

# Check VIF for multicollinearity
cat("\nVIF for Full Model:\n")
     # VIF (Variance Inflation Factor) tells that if predictors are too correlated.
     # If VIF > 5 → potential multicollinearity --> that variable may be redundant.
print(vif(full_model))

# Final Model Decision
   #1. raptor1_pre coefficient = 0.0016 (very small)
   #2. p-value = 0.7514 (not statistically significant)
   #3. Adjusted R² dropped from 0.01395 (base model) to 0.01133 (full model) 
   #4. VIF = ~1.35 (no multicollinearity issue)

 #  Even though VIF is okay, it’s better to remove it because it adds no predictive power.

final_model <- base_model
cat("\nFinal Model Summary (after removing insignificant variables):\n")
print(summary(final_model))

  # Model Fit :- 
  # Adjusted R-squared = 0.0139 → Only ~1.4% of the variation in score difference is ......
  #     explained by the model.
  # This is low, meaning other unaccounted factors likely influence game outcomes.
  # F-statistic p-value = 0.03408
  # The overall model is statistically significant (p < 0.05), so at least one predictor ......
  #     contributes meaningfully.

  # 1. Predictor: elo_prob1 
         # Coefficient = 7.299
         # p-value = 0.01203
         # Statistically significant — for every 1 unit increase in team 1’s Elo win probability.... 
         #     (from 0 to 1), the expected score difference increases by ~7.3 points.
         # In other words, Elo rating is a useful predictor of the margin by which a team might win.


 # 2. Predictor: strength_cat_raptor Strong vs. Weak
         # Coefficient = -2.107
         # p-value = 0.4407
         # Not statistically significant — this suggests that whether a game was "Strong vs. Weak" vs. ...
         #     "Even" (based on RAPTOR) does not significantly affect score margin.


# -------------------------
# Regression Analysis - Diagnostic Tests
# -------------------------
cat("\nRegression Diagnostics:\n")

# 1. RESET Test (Model Specification)
reset_result <- resettest(final_model, power = 2:3, type = "fitted")
cat("\nRESET Test:\n")
print(reset_result)
# Interpretation: The Ramsey RESET test (p = 0.1548) suggests that the model is correctly specified, ......
#      with no significant evidence of missing nonlinear terms or omitted variables.

# 2. Breusch-Pagan Test (Heteroskedasticity)
bp_result <- bptest(final_model)
cat("\nBreusch-Pagan Test:\n")
print(bp_result)
# Interpretation: p < 0.02146 (p < 0.05) The Breusch-Pagan test indicates heteroskedasticity is......
#      present in the model (p = 0.021), meaning the residual variance is not constant.

# 3. White Test (Alternative for Heteroskedasticity)
white_result <- bptest(final_model, ~ fitted.values(final_model) + I(fitted.values(final_model)^2))
cat("\nWhite Test:\n")
print(white_result)
# Interpretation:  p < 0.002283 (even more significant)The White test confirms heteroskedasticity, ....
#    reinforcing the result of the Breusch-Pagan test. This justifies the use of robust standard errors.

# 4. Normality Test (Shapiro-Wilk on Residuals)
normality_result <- shapiro.test(residuals(final_model))
cat("\nShapiro-Wilk Normality Test:\n")
print(normality_result)
# Interpretation: p-value = 3.456e-16 (way below 0.05), The residuals are not normally distributed (p < 0.05),... 
#     which affects the accuracy of standard errors and p-values.

# 5. VIF (Multicollinearity)
cat("\nVIF for Final Model:\n")
print(vif(final_model))
# Interpretation: VIF for all variables ≈ 1.001, No multicollinearity is present. .....
#    All predictors are statistically independent enough to be trusted in the model.



library(sandwich)  # For robust standard errors (vcovHC)

# -------------------------
# Address Heteroskedasticity with Robust Standard Errors
# -------------------------
cat("\nFinal Model with Robust Standard Errors (to address heteroskedasticity):\n")
robust_results <- coeftest(final_model, vcov = vcovHC(final_model, type = "HC1"))
print(robust_results)
# Interpretation:
#  To account for heteroskedasticity, robust standard errors were applied.
#  After adjustment:
  
     # elo_prob1 remains significant (p = 0.0314)
     # strength_cat_raptor remains not significant (p = 0.3071)


# -------------------------
# Interpretation of Final Model Coefficients
# -------------------------
cat("\nInterpretation of Final Model Coefficients:\n")
coef_summary <- summary(final_model)$coefficients
print(coef_summary)
# Final Interpretation of Coefficients
      # 1. elo_prob1
           #  Estimate = 7.3
           # p-value ≈ 0.031 (robust SE)
        # A higher win probability for Team 1 leads to a larger score difference. 
      # This is statistically significant and shows that Elo rating is a useful predictor.

     # 2. strength_cat_raptorStrong vs. Weak
          # Estimate = -2.1
          # p-value ≈ 0.44 (original) / 0.30 (robust) → not significant
        # Games classified as “Strong vs. Weak” do not show a significantly different ....
        #    average score difference compared to “Even” games.

# ------------- ------ -------------- 

# Univariate Chart 1: Histogram of score_diff
# Purpose: To Show the distribution of game competitiveness (score differences) across all games.
# Insight: Helps bettors understand the typical margin of victory, ....
# .......identifying whether most games are close or blowouts.

library(ggplot2)

ggplot(game_data, aes(x = score_diff)) +
  geom_histogram(binwidth = 5, fill = "skyblue", color = "black") +
  labs(title = "Distribution of Score Differences in NBA Games (2020)",
       x = "Score Difference (Points)",
       y = "Count") +
  theme_minimal()

# Univariate Chart 2: Bar Chart of strength_cat_raptor
# Purpose: To Show the frequency of games by RAPTOR strength category ("Strong vs. Weak" vs. "Even").
# Insight: Helps coaches understand how often games involve significant strength disparities,...
#  ....informing preparation strategies.

ggplot(game_data, aes(x = strength_cat_raptor)) +
  geom_bar(fill = "lightgreen", color = "black") +
  labs(title = "Number of NBA Games by RAPTOR Strength Category (2020)",
       x = "Strength Category (Based on RAPTOR Difference)",
       y = "Number of Games") +
  theme_minimal()

# Bivariate Chart 1: Scatter Plot of score_diff vs. elo_prob1
# Purpose:To  Explore the relationship between Team 1’s Elo win probability 
# ...and the actual score difference.
# Insight: Helps bettors see if higher Elo probabilities correlate with larger margins, ....
# ...supporting the regression finding that elo_prob1 is a significant predictor.

ggplot(game_data, aes(x = elo_prob1, y = score_diff)) +
  geom_point(alpha = 0.6, color = "blue") +
  geom_smooth(method = "lm", color = "red", se = FALSE) +
  labs(title = "Score Difference vs. Elo Win Probability for Team 1 (2020)",
       x = "Elo Win Probability (Team 1)",
       y = "Score Difference (Points)") +
  theme_minimal()

# Bivariate Chart 2: Boxplot of score_diff by strength_cat_raptor
# Purpose: To Compare the distribution of score differences across RAPTOR strength categories.
# Insight: Helps coaches see if "Strong vs. Weak" games lead to larger or smaller margins compared to ...
# .... "Even" games, supporting the regression finding that strength_cat_raptor is not significant.

ggplot(game_data, aes(x = strength_cat_raptor, y = score_diff)) +
  geom_boxplot(fill = "lightcoral", color = "black") +
  labs(title = "Score Difference by RAPTOR Strength Category (2020)",
       x = "Strength Category (Based on RAPTOR Difference)",
       y = "Score Difference (Points)") +
  theme_minimal()

# Purpose: Visualize the relationship between score_diff and elo_prob1, with additional context 
#  ...from strength_cat_raptor (color) and raptor_diff (size).
# Insight: Provides a comprehensive view for bettors and coaches, showing how Elo probability, ...
# ...RAPTOR strength category, and the magnitude of RAPTOR difference interact to 
#...influence game competitiveness.

ggplot(game_data, aes(x = elo_prob1, y = score_diff, color = strength_cat_raptor, size = abs(raptor_diff))) +
  geom_point(alpha = 0.7) +
  labs(title = "Score Difference vs. Elo Win Probability by Strength Category and RAPTOR Difference (2020)",
       x = "Elo Win Probability (Team 1)",
       y = "Score Difference (Points)",
       color = "Strength Category",
       size = "Absolute RAPTOR Difference") +
  theme_minimal()