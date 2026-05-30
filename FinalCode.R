data <- read.csv("C:/Users/krish/OneDrive - Bentley University/LSE/ST201/Project/UKDA-7724-csv/csv/eqls_2011.csv")

####Data Cleaning
##Load Data

##Only include UK data
uk_data <- data[data$Y11_Country == 27, ]

##Include only relevant variables: 18 predictors and 1 DV
vars <- c(
  "Y11_Q41",
  "Y11_Accommproblems",
  "Y11_Q50a", "Y11_Q50b", "Y11_Q50d", "Y11_Q50e",
  "Y11_Agecategory", "Y11_HH2a", "Y11_Education",
  "Y11_Q31", "Y11_RuralUrban",
  "Y11_Q57", "Y11_Q58", "Y11_Q59a",
  "Y11_Q42", "Y11_Q43",
  "Y11_Q46a", "Y11_Q46b", "Y11_Q46c"
)

uk_data <- uk_data[, vars]

##Drop any missing data
uk_data_clean <- na.omit(uk_data)

##Convert the categorical/ordinal variables into factor variables 
##Need so R doesn't treat them as continuous values. 17 converted total
uk_data_clean$Y11_Agecategory <- as.factor(uk_data_clean$Y11_Agecategory)
uk_data_clean$Y11_HH2a <- as.factor(uk_data_clean$Y11_HH2a)
uk_data_clean$Y11_Education <- as.factor(uk_data_clean$Y11_Education)
uk_data_clean$Y11_Q31 <- as.factor(uk_data_clean$Y11_Q31)
uk_data_clean$Y11_RuralUrban <- as.factor(uk_data_clean$Y11_RuralUrban)
uk_data_clean$Y11_Q57 <- as.factor(uk_data_clean$Y11_Q57)
uk_data_clean$Y11_Q58 <- as.factor(uk_data_clean$Y11_Q58)
uk_data_clean$Y11_Q59a <- as.factor(uk_data_clean$Y11_Q59a)
uk_data_clean$Y11_Q42 <- as.factor(uk_data_clean$Y11_Q42)
uk_data_clean$Y11_Q43 <- as.factor(uk_data_clean$Y11_Q43)
uk_data_clean$Y11_Q46a <- as.factor(uk_data_clean$Y11_Q46a)
uk_data_clean$Y11_Q46b <- as.factor(uk_data_clean$Y11_Q46b)
uk_data_clean$Y11_Q46c <- as.factor(uk_data_clean$Y11_Q46c)
uk_data_clean$Y11_Q50a <- as.factor(uk_data_clean$Y11_Q50a)
uk_data_clean$Y11_Q50b <- as.factor(uk_data_clean$Y11_Q50b)
uk_data_clean$Y11_Q50d <- as.factor(uk_data_clean$Y11_Q50d)
uk_data_clean$Y11_Q50e <- as.factor(uk_data_clean$Y11_Q50e)

##Y11_Education is supposed to have 3 categories but also includes 3 additional ones from non-substantive responses (completed education abroad, don't know, refusal)
##Using the table command, we see the irrelevant responses only contribute 24 observations total, so it's appropriate to drop them.
table(uk_data_clean$Y11_Education)

##Drop observations
uk_data_clean$Y11_Education[uk_data_clean$Y11_Education %in% c("4","5","6")] <- NA
uk_data_clean$Y11_Education <- droplevels(uk_data_clean$Y11_Education)
uk_data_clean <- na.omit(uk_data_clean)

############## Exploratory Data Analysis ############## 

##Summary statistics
summary(uk_data_clean)

##Distribution of happiness (DV)
hist(uk_data_clean$Y11_Q41, 
     main = "Distribution of Happiness (Y11_Q41)",
     xlab = "Happiness Score (1-10)",
     col = "blue")

##Note: The histogram displays a rightward skew for higher happiness scores. This violates the normality assumption. Explained more in the report.
##Note: Y11_Accommproblems is heavily skewed toward zero, with the majority of respondents having no accommodation issues. We were considering transforming it into a binomial factor variable (no/some) but ultimately believe it will best be represented/kept as a numeric value.
############## Model Building ############## 
first_model <- lm(Y11_Q41 ~ Y11_Accommproblems + Y11_Q50a + Y11_Q50b + 
                    Y11_Q50d + Y11_Q50e + Y11_Agecategory + Y11_HH2a + 
                    Y11_Education + Y11_Q31 + Y11_RuralUrban + Y11_Q57 + 
                    Y11_Q58 + Y11_Q59a + Y11_Q42 + Y11_Q43 + Y11_Q46a + 
                    Y11_Q46b + Y11_Q46c, 
                  data = uk_data_clean)

summary(first_model)

##VIF for multicollinearity 
library(car)
vif(first_model)
##All values below 2. No multicollinearity found.

##Backwards/Forwards selection using BIC
library(MASS)

# Backward stepwise 
backward_model <- stepAIC(first_model, direction = "backward", 
                          k = log(nrow(uk_data_clean)))

# Forward stepwise 
null_model <- lm(Y11_Q41 ~ 1, data = uk_data_clean)
forward_model <- stepAIC(null_model, direction = "forward",
                         scope = formula(first_model),
                         k = log(nrow(uk_data_clean)))
summary(backward_model)
summary(forward_model)
##Results Backwards: 5 variables, adjusted R-Squared = 0.3514, BIC = 2080.75, RSE = 1.599
##Results Forwards: 6 variables, adjusted R-Squared = 0.3596, BIC = 2087.44, RSE = 1.589
##Both agree that Y11_[m.2.1]Q46c (depression), Y11_Q46b (loneliness), Y11_Q42 (health), Y11_Q59a (heating affordability), and Y11_Agecategory are the strongest predictors

##stepwise selection line graph of adj R-squared and BIC at each predictor number
library(ggplot2)

n <- nrow(uk_data_clean)
all_vars <- attr(terms(first_model), "term.labels")

## Forward
forward_bic <- c()
forward_adjr2 <- c()
forward_nvars <- c()
current_vars <- c()

for(i in 1:length(all_vars)) {
  remaining <- setdiff(all_vars, current_vars)
  bics <- sapply(remaining, function(v) {
    f <- as.formula(paste("Y11_Q41 ~", paste(c(current_vars, v), collapse = " + ")))
    BIC(lm(f, data = uk_data_clean))
  })
  best <- names(which.min(bics))
  current_vars <- c(current_vars, best)
  f_best <- as.formula(paste("Y11_Q41 ~", paste(current_vars, collapse = " + ")))
  m_best <- lm(f_best, data = uk_data_clean)
  forward_bic   <- c(forward_bic,   BIC(m_best))
  forward_adjr2 <- c(forward_adjr2, summary(m_best)$adj.r.squared)
  forward_nvars <- c(forward_nvars, length(coef(m_best)) - 1)
}

## Backward
backward_bic <- c()
backward_adjr2 <- c()
backward_nvars <- c()
current_vars <- all_vars

for(i in 1:length(all_vars)) {
  if(length(current_vars) == 0) break
  bics <- sapply(current_vars, function(v) {
    remaining <- setdiff(current_vars, v)
    if(length(remaining) == 0) return(Inf)
    f <- as.formula(paste("Y11_Q41 ~", paste(remaining, collapse = " + ")))
    BIC(lm(f, data = uk_data_clean))
  })
  worst <- names(which.min(bics))
  current_vars <- setdiff(current_vars, worst)
  if(length(current_vars) == 0) break
  f_curr <- as.formula(paste("Y11_Q41 ~", paste(current_vars, collapse = " + ")))
  m_curr <- lm(f_curr, data = uk_data_clean)
  backward_bic   <- c(backward_bic,   BIC(m_curr))
  backward_adjr2 <- c(backward_adjr2, summary(m_curr)$adj.r.squared)
  backward_nvars <- c(backward_nvars, length(coef(m_curr)) - 1)
}

## Combine
bic_df <- rbind(
  data.frame(n_vars = forward_nvars,  BIC = forward_bic,   AdjR2 = forward_adjr2,  Method = "Forward"),
  data.frame(n_vars = backward_nvars, BIC = backward_bic,  AdjR2 = backward_adjr2, Method = "Backward")
)

## Find minimums
fwd_min_n <- forward_nvars[which.min(forward_bic)]
bwd_min_n <- backward_nvars[which.min(backward_bic)]
fwd_max_n <- forward_nvars[which.max(forward_adjr2)]
bwd_max_n <- backward_nvars[which.max(backward_adjr2)]

## BIC plot
p1 <- ggplot(bic_df, aes(x = n_vars, y = BIC, color = Method, group = Method)) +
  geom_line(size = 0.8) +
  geom_point(size = 2) +
  geom_vline(xintercept = fwd_min_n, linetype = "dashed", color = "red",  alpha = 0.7) +
  geom_vline(xintercept = bwd_min_n, linetype = "dashed", color = "blue", alpha = 0.7) +
  annotate("text", x = fwd_min_n + 0.5, y = max(bic_df$BIC) * 0.99,
           label = paste0("n=", fwd_min_n), color = "red",  size = 3.5) +
  annotate("text", x = bwd_min_n + 0.5, y = max(bic_df$BIC) * 0.97,
           label = paste0("n=", bwd_min_n), color = "blue", size = 3.5) +
  scale_color_manual(values = c("Backward" = "blue", "Forward" = "red")) +
  labs(title = "BIC vs Number of Variables",
       x = "Number of Coefficients (excluding intercept)",
       y = "BIC", color = "Method") +
  theme_minimal() +
  theme(legend.position = "bottom")

## Adjusted R2 plot
p2 <- ggplot(bic_df, aes(x = n_vars, y = AdjR2, color = Method, group = Method)) +
  geom_line(size = 0.8) +
  geom_point(size = 2) +
  geom_vline(xintercept = fwd_max_n, linetype = "dashed", color = "red",  alpha = 0.7) +
  geom_vline(xintercept = bwd_max_n, linetype = "dashed", color = "blue", alpha = 0.7) +
  annotate("text", x = fwd_max_n + 0.5, y = min(bic_df$AdjR2) * 1.01,
           label = paste0("n=", fwd_max_n), color = "red",  size = 3.5) +
  annotate("text", x = bwd_max_n + 0.5, y = min(bic_df$AdjR2) * 1.00,
           label = paste0("n=", bwd_max_n), color = "blue", size = 3.5) +
  scale_color_manual(values = c("Backward" = "blue", "Forward" = "red")) +
  labs(title = "Adjusted R² vs Number of Variables",
       x = "Number of Coefficients (excluding intercept)",
       y = "Adjusted R²", color = "Method") +
  theme_minimal() +
  theme(legend.position = "bottom")

## Save side by side
library(gridExtra)
combined <- arrangeGrob(p1, p2, ncol = 2)
ggsave("bic_adjr2_plot.png", combined, width = 14, height = 5, dpi = 300)
##################################################
## Feature Selection WITH Interaction Terms
##################################################

## Build full model with interaction terms added
full_model_interactions <- lm(Y11_Q41 ~ Y11_Accommproblems + Y11_Q50a + Y11_Q50b + 
                                Y11_Q50d + Y11_Q50e + Y11_Agecategory + Y11_HH2a + 
                                Y11_Education + Y11_Q31 + Y11_RuralUrban + Y11_Q57 + 
                                Y11_Q58 + Y11_Q59a + Y11_Q42 + Y11_Q43 + Y11_Q46a + 
                                Y11_Q46b + Y11_Q46c +
                                Y11_Accommproblems:Y11_RuralUrban +
                                Y11_Q50d:Y11_RuralUrban,
                              data = uk_data_clean)

summary(full_model_interactions)
## Y11_Q50d2:Y11_RuralUrban2 (immediate neighborhood has moderate crime * town or city), 
##Y11_Q50d3:Y11_RuralUrban2 (immediate neighborhood has no crime * town or city). 
##significant in the model^

## Backward stepwise with interactions
backward_model_int <- stepAIC(full_model_interactions, direction = "backward",
                              k = log(nrow(uk_data_clean)))

## Forward stepwise with interactions
null_model <- lm(Y11_Q41 ~ 1, data = uk_data_clean)
forward_model_int <- stepAIC(null_model, direction = "forward",
                             scope = formula(full_model_interactions),
                             k = log(nrow(uk_data_clean)))

summary(backward_model_int)
summary(forward_model_int)

## Drops both of the interaction terms, so they aren't significant enough to include in our full model

##################################################
## Compare all 4 candidate models in a summary table
##################################################

## Helper to extract BIC, Adj R2, n variables
model_summary_stats <- function(model, name) {
  s <- summary(model)
  n <- nrow(model$model)
  k <- length(coef(model)) - 1  # exclude intercept
  bic <- BIC(model)
  data.frame(
    Model = name,
    N_predictors = k,
    Adj_R2 = round(s$adj.r.squared, 4),
    BIC = round(bic, 2)
  )
}

model_comparison <- rbind(
  model_summary_stats(backward_model,     "Backward (no interactions)"),
  model_summary_stats(forward_model,      "Forward (no interactions)"),
  model_summary_stats(backward_model_int, "Backward + Interactions"),
  model_summary_stats(forward_model_int,  "Forward + Interactions")
)

print(model_comparison)

## Final model is the initial backward model.It has the same BIC as the backwards w interactions because none of the interaction terms were kept. Will elaborate more in report.

final_model <- backward_model  

##################################################
## Model Diagnostics on Final Model
##################################################

par(mfrow = c(2, 2))
plot(final_model)
## Panel 1 — Residuals vs Fitted: checks linearity and homoskedasticity
## Panel 2 — Normal Q-Q: checks normality of residuals
## Panel 3 — Scale-Location: checks homoskedasticity (sqrt standardised residuals)
## Panel 4 — Residuals vs Leverage: identifies influential points / outliers

## Cook's distance to flag influential observations
cooksd <- cooks.distance(final_model)
influential <- which(cooksd > .5)
cat("Number of influential observations (Cook's D > .5):", length(influential), "\n")
print(influential)

##there is some possible heteroskedasticity as seen in panel 1/3
##some deviation in q-q plot tails, small non normality, but not enough to indicate non-normality of error terms
##no points greater than .5 cooks distance. As indicated by panel 4 but also calculated for each point.
##this plot is in the appendix

## Reset plot layout
par(mfrow = c(1, 1))

##################################################
## K-Fold Cross Validation
##################################################

library(caret)

## Set seed for reproducibility
set.seed(123)

## Define cross-validation settings
cv_control <- trainControl(method = "cv", number = 10)

## CV for backward model (no interactions)
cv_backward <- train(formula(backward_model), 
                     data = uk_data_clean,
                     method = "lm",
                     trControl = cv_control)

## CV for forward model (no interactions)
cv_forward <- train(formula(forward_model),
                    data = uk_data_clean,
                    method = "lm",
                    trControl = cv_control)

## CV for backward model with interactions
cv_backward_int <- train(formula(backward_model_int),
                         data = uk_data_clean,
                         method = "lm",
                         trControl = cv_control)

## CV for forward model with interactions
cv_forward_int <- train(formula(forward_model_int),
                        data = uk_data_clean,
                        method = "lm",
                        trControl = cv_control)

## Compile CV MSE results (RMSE^2 = MSE)
cv_results <- data.frame(
  Model = c("Backward", "Forward", 
            "Backward + Interactions", "Forward + Interactions"),
  CV_MSE_k10 = round(c(cv_backward$results$RMSE^2,
                       cv_forward$results$RMSE^2,
                       cv_backward_int$results$RMSE^2,
                       cv_forward_int$results$RMSE^2), 4)
)

print(cv_results)

## Also do k=5 for comparison
cv_control_k5 <- trainControl(method = "cv", number = 5)

cv_backward_k5    <- train(formula(backward_model),     data = uk_data_clean, method = "lm", trControl = cv_control_k5)
cv_forward_k5     <- train(formula(forward_model),      data = uk_data_clean, method = "lm", trControl = cv_control_k5)
cv_backward_int_k5 <- train(formula(backward_model_int), data = uk_data_clean, method = "lm", trControl = cv_control_k5)
cv_forward_int_k5  <- train(formula(forward_model_int),  data = uk_data_clean, method = "lm", trControl = cv_control_k5)

## LOOCV
cv_control_loocv <- trainControl(method = "LOOCV")

cv_backward_loocv     <- train(formula(backward_model),     data = uk_data_clean, method = "lm", trControl = cv_control_loocv)
cv_forward_loocv      <- train(formula(forward_model),      data = uk_data_clean, method = "lm", trControl = cv_control_loocv)
cv_backward_int_loocv <- train(formula(backward_model_int), data = uk_data_clean, method = "lm", trControl = cv_control_loocv)
cv_forward_int_loocv  <- train(formula(forward_model_int),  data = uk_data_clean, method = "lm", trControl = cv_control_loocv)

## Updated full results table with LOOCV
cv_results_full <- data.frame(
  Model = c("Backward", "Forward",
            "Backward + Interactions", "Forward + Interactions"),
  CV_MSE_k5   = round(c(cv_backward_k5$results$RMSE^2,
                        cv_forward_k5$results$RMSE^2,
                        cv_backward_int_k5$results$RMSE^2,
                        cv_forward_int_k5$results$RMSE^2), 4),
  CV_MSE_k10  = round(c(cv_backward$results$RMSE^2,
                        cv_forward$results$RMSE^2,
                        cv_backward_int$results$RMSE^2,
                        cv_forward_int$results$RMSE^2), 4),
  CV_MSE_LOOCV = round(c(cv_backward_loocv$results$RMSE^2,
                         cv_forward_loocv$results$RMSE^2,
                         cv_backward_int_loocv$results$RMSE^2,
                         cv_forward_int_loocv$results$RMSE^2), 4)
)

print(cv_results_full)

## forward + interactions has the lowest CV MSE, but since we're looking for inference over prediction, we wanna use the backwards one (for discussion section)

