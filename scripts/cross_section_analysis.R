#SETUP

rm(list = ls()) 

PackageNames <- c("tidyverse", "stargazer", "magrittr", "car", "readxl", "lmtest", "whitestrap", "olsrr", "tseries", "car", "glmnet")
for(i in PackageNames){
  if(!require(i, character.only = T)){
    install.packages(i, dependencies = T)
    require(i, character.only = T)
  }
}

directory <- "D:/Facultate/Econometrie/ProiectEconometrie/"

# PRELUARE DATASET

dataset_directory <- "D:/Facultate/Econometrie/ProiectEconometrie/dataset/"

df <- read_excel(paste0(dataset_directory, "proiect-dataset-cross-section.xlsx"))

# FILTRARE DATASET

variables_df <- df[, 3:ncol(df)]
variables_without_dependent <- variables_df[, 2:ncol(variables_df)]
view(variables_df)

# MODEL REGRESIE MULTIFACTORIALA

model <- lm(`House_Price_Index_Reference_2015_=_100` ~ ., data = variables_df) 

summary(model)

# MODEL BAZAT PE INFLATIE SI RATA DOBANZII

colnames(variables_df) <- gsub("[\\(\\)%\\+]", "", colnames(variables_df))
colnames(variables_df) <- gsub(" ", "_", colnames(variables_df))

used_cols <- c("House_Price_Index_Reference_2015_=_100", "HICP_Inflation_rate_", "Harmonised_long_term_interest_rates_for_a_term_to_maturity_of_10_years", "Region_dummy_variable")

df_kept_vars <- variables_df[,used_cols]

model_initial <- lm(`House_Price_Index_Reference_2015_=_100` ~ 
                      HICP_Inflation_rate_ +
                      Harmonised_long_term_interest_rates_for_a_term_to_maturity_of_10_years, 
                    data = variables_df)

summary(model_initial)

# HOMOSCEDISCITATEA

bptest(model_initial)

white(model_initial)

# AUTOCORELARE

residuals_model <- residuals(model_initial)

acf(residuals_model, main = "Graficul ACF al Reziduurilor")

dwtest(model_initial)

bgtest(model_initial, order = 1)

bgtest(model_initial, order = 2)

bgtest(model_initial, order = 3)
# IPOTEZA DE NORMALITATEA

shapiro.test(residuals(model_initial))

jarque.bera.test(residuals(model_initial))

ols_test_normality(model_initial)

# ANALIZA GRAFICA A NORMALITATII

qqnorm(residuals(model_initial))
qqline(residuals(model_initial), col = "blue")

fitted_values <- fitted(model_initial)
residuals_values <- residuals(model_initial)

plot(fitted_values, residuals_values,
     main = "Reziduuri vs Valori Ajustate",
     xlab = "Valori Ajustate (Fitted Values)",
     ylab = "Reziduuri",
     pch = 16, col = "black")

abline(h = 0, col = "red", lty = 2)

cook <- cooks.distance(model_initial)

plot(cook, 
     type = "h", 
     main = "Cook's Distance Chart", 
     ylab = "Cook's D", 
     xlab = "Observation")

threshold <- 4 / nrow(df)
abline(h = threshold, col = "red", lty = 2)

influential_points <- which(cook > threshold)

text(x = influential_points, 
     y = cook[influential_points], 
     labels = influential_points, 
     col = "blue", pos = 4)
influential_obs <- which(cook > (4 / nrow(variables_df)))
variables_df[influential_obs,]

# VERIFICARE MODEL FARA VALORI EXTREME
df_no_influentials <- variables_df[-influential_obs,]
model_no_influential <- lm(`House Price Index (Reference 2015 = 100)` ~ ., data = df_no_influentials)
summary(model_no_influential)

# TESTARE REGRESIE CU METODA ROBUSTA
colnames(variables_df) <- gsub("[\\(\\)%\\+]", "", colnames(variables_df))
colnames(variables_df) <- gsub(" ", "_", colnames(variables_df))

view(variables_df)

robust_model <- rlm(`House_Price_Index_Reference_2015_=_100` ~ 
                      Government_revenue_from_property_tax_million_euro +
                      HICP_Inflation_rate_ +
                      Unemployment_rate_Percentage_of_labour_force +
                      Income_tax__social_contributions_rate_ +
                      Median_household_net_income_euro +
                      Rate_of_total_population_change_ +
                      Harmonised_long_term_interest_rates_for_a_term_to_maturity_of_10_years, 
                    data = variables_df)

summary(robust_model)

plot(fitted(robust_model), residuals(robust_model),
     main = "Reziduuri vs Valori Ajustate ROBUST",
     xlab = "Valori Ajustate (Fitted Values)",
     ylab = "Reziduuri",
     pch = 16, col = "black")

abline(h = 0, col = "red", lty = 2)

# PROGNOZA
model_initial_cols <- variables_df[, c("House_Price_Index_Reference_2015_=_100", 
                                       "HICP_Inflation_rate_", 
                                       "Harmonised_long_term_interest_rates_for_a_term_to_maturity_of_10_years")]

n <- nrow(model_initial_cols)

set.seed(123)
training_index <- sample(1:n, size = 0.8 * n)

training_set <- model_initial_cols[training_index, ]
test_set <- model_initial_cols[-training_index, ]

training_model <- lm(`House_Price_Index_Reference_2015_=_100` ~., data=model_initial_cols)

test_predictions <- predict(training_model, newdata = test_set)

mape <- mean(
  abs((test_set$`House_Price_Index_Reference_2015_=_100` - test_predictions) 
      / test_set$`House_Price_Index_Reference_2015_=_100`)) * 100
print(paste("MAPE = ", mape))

new_data <- data.frame(
  "HICP_Inflation_rate_" = c(5.0, 6.0),
  "Harmonised_long_term_interest_rates_for_a_term_to_maturity_of_10_years" = c(1.5, 2.0)
)

out_of_sample_prediction <- predict(
  training_model, 
  newdata = new_data, 
  interval = "confidence",
  level = 0.90)

print(out_of_sample_prediction)

model_calibrat <- training_model

summary(model_calibrat)

# IDENTIFICAREA MODELULUI OPTIM

# REGRESIE NELINIARA

model_neliniar <- lm(Price_Index ~ 
                       Inflation_Rate +
                       Interest_Rates +
                       I(Inflation_Rate^2) +
                       I(Interest_Rates^2),
                    data = df_kept_vars
                     )
summary(model_neliniar)

reset_test <- linearHypothesis(model_neliniar, c("I(Inflation_Rate^2) = 0", "I(Interest_Rates^2) = 0")) 

print(reset_test)

# TEST CHOW

# Definire subset pe baza variabilei dummy
subset1 <- subset(df_kept_vars, Region_dummy_variable == 0)

subset2 <- subset(df_kept_vars, Region_dummy_variable == 1)

# Modelele de regresie separate dupa variabila dummy
model1_chow <- lm(`House_Price_Index_Reference_2015_=_100` ~., data=subset1)

model2_chow <- lm(`House_Price_Index_Reference_2015_=_100` ~., data=subset2)

# Modelul combinat
model_combined <- model_calibrat

# Calculul RSS
RSS_combined <- sum(residuals(model_combined)^2)
RSS1 <- sum(residuals(model1_chow)^2)
RSS2 <- sum(residuals(model2_chow)^2)

# Calcul F-statistic
n1 <- nrow(subset1)
n2 <- nrow(subset2)
k <- length(coefficients(model_combined))  # Numărul de coeficienți

F_stat <- ((RSS_combined - (RSS1 + RSS2)) / k) / ((RSS1 + RSS2) / (n1 + n2 - 2 * k))
p_value <- pf(F_stat, df1 = k, df2 = (n1 + n2 - 2 * k), lower.tail = FALSE)

# Rezultatele
cat("Statistica F:", F_stat, "\n")
cat("P-Value:", p_value, "\n")

# IMBUNATATIREA MODELULUI 
colnames(df_kept_vars) <- c("Price_Index", "Inflation_Rate", "Interest_Rates", "Region")

model_log_lin <- lm(log(Price_Index) ~
                      Inflation_Rate +
                      Interest_Rates, 
                      data = df_kept_vars)
summary(model_log_lin)

df_kept_vars$Interest_Rates_adj <- ifelse(df_kept_vars$Interest_Rates <= 0, 0.0001, df_kept_vars$Interest_Rates)

model_log_log <- lm(log(Price_Index) ~ 
                      log(Inflation_Rate) + 
                      log(Interest_Rates_adj), 
                    data = df_kept_vars)
summary(model_log_log)

model_lin_log <- lm(Price_Index ~
                      log(Inflation_Rate) +
                      log(Interest_Rates_adj), 
                    data = df_kept_vars)
summary(model_lin_log)

summary(model_calibrat)

AIC(model_calibrat, model_lin_log, model_log_lin, model_log_log)
BIC(model_calibrat, model_lin_log, model_log_lin, model_log_log)

mape_calc <- function(actual, predicted) {
  mean(abs((actual - predicted) / actual)) * 100
}

predictions_log_lin <- predict(model_log_lin)
mape_log_line <- mape_calc(df_kept_vars$Price_Index, exp(predictions_log_lin))

cat("MAPE original:", mape, "\n")
cat("MAPE log-lin:", mape_log_line, "\n")

# ADAUGARE VARIABILA DUMMY SI TERMENI DE INTERACTIUNE

model_dummy_interaction <- lm(Price_Index ~ 
                                Inflation_Rate + 
                                Interest_Rates + 
                                Region + 
                                Inflation_Rate:Region + 
                                Interest_Rates:Region, 
                              data = df_kept_vars)
summary(model_dummy_interaction)

# ANALIZAREA BENEFICIILOR MODIFICARII MODELULUI

model_dummy <- lm(Price_Index ~ Inflation_Rate + Interest_Rates + Region, data = df_kept_vars)
model_calibrat <- lm(Price_Index ~ Inflation_Rate + Interest_Rates, data = df_kept_vars)
anova(model_calibrat, model_dummy_interaction)

# PROGNOZA PE MODELUL OPTIM

model_dummy <- lm(Price_Index ~ Inflation_Rate + Interest_Rates + Region, data = df_kept_vars)

prognosis_dummy <- data.frame(
  Inflation_Rate = c(3),  
  Interest_Rates = c(1.5),  
  Region = 1
)

prediction_dummy <- predict(model_dummy, newdata = prognosis_dummy, interval = "confidence")

print(prediction_dummy)

prognosis_data <- data.frame(
  Inflation_Rate = c(3),  # Creștere moderată de 3%
  Interest_Rates = c(1.5),  # Scădere cu 1% (ex: de la 2.5% la 1.5%)  # Interacțiunea dobânzi x regiune
)

prediction <- predict(model_calibrat, newdata = prognosis_data, interval = "confidence")

print(prediction)

# APLICAREA TEHNICILOR DE REGULIZARE

# LASSO

X <- as.matrix(variables_without_dependent)
Y <- df_kept_vars$Price_Index

lasso_model <- glmnet(X, Y, alpha = 1)
plot(lasso_model, xvar="lambda", label = TRUE)
abline(v = log(best_lambda), col = "red", lty = 2)

cv_lasso <- cv.glmnet(X, Y, alpha = 1)

best_lambda <- cv_lasso$lambda.min

lasso_best <- glmnet(X, Y, alpha = 1, lambda = best_lambda)

coef(lasso_best)

cat("lambda min = ", best_lambda)

colnames(variables_without_dependent) <- c(
  "Government_Property_Revenue",
  "HICP_Inflation",              # În loc de "HICP_Inflation_rate"
  "Long_Term_Interest_Rate",     # În loc de "Harmonised_long_term_interest_rates_for_a_term_to_maturity_of_10_years"
  "Median_Income",               # În loc de "Median_household_net_income_euro"
  "Property_Tax_Revenue",        # În loc de "Government_revenue_from_property_tax_million_euro"
  "Population_Change",           # În loc de "Rate_of_total_population_change"
  "Income_Tax_Rate",             # În loc de "Income_tax_social_contributions_rate"
  "Region_Dummy"                 # În loc de "Region_dummy_variable"
)

prognosis_lasso <- data.frame(
  Government_Property_Revenue = mean(variables_without_dependent$Government_Property_Revenue, na.rm = TRUE),
  HICP_Inflation = c(3),
  Long_Term_Interest_Rate = c(1.5),
  Median_Income = mean(variables_without_dependent$Median_Income, na.rm = TRUE),
  Property_Tax_Revenue = mean(variables_without_dependent$Property_Tax_Revenue, na.rm = TRUE),
  Population_Change = mean(variables_without_dependent$Population_Change, na.rm = TRUE),
  Income_Tax_Rate = mean(variables_without_dependent$Income_Tax_Rate, na.rm = TRUE),
  Region_Dummy = 1  
)

predict_lasso <- predict(lasso_best, s = best_lambda, newx = prognosis_lasso)
predict_lasso

# RIDGE

ridge_model <- cv.glmnet(X, Y, alpha = 0)

best_lambda <- ridge_model$lambda.min
cat("Valoarea optimă pentru lambda este:", best_lambda, "\n")

ridge_best <- glmnet(X, Y, alpha = 0, lambda = best_lambda)
coef(ridge_best)

plot(ridge_model)

abline(v = log(best_lambda), col = "red", lty = 2)

prognosis_ridge <- prognosis_lasso

predict_ridge <- predict(lasso_best, s = best_lambda, newx = prognosis_ridge)
predict_ridge

# ELASTIC NET

elastic_net_model <- cv.glmnet(X, Y, alpha = 0.5)

best_lambda <- elastic_net_model$lambda.min
cat("Valoarea optimă pentru lambda este:", best_lambda, "\n")

elastic_net_best <- glmnet(X, Y, alpha = 0.5, lambda = best_lambda)
print(coef(elastic_net_best))

plot(elastic_net_model)

abline(v = log(best_lambda), col = "red", lty = 2)

prognosis_elastic_net <- prognosis_lasso

predict_elastic_net <- predict(elastic_net_best, s = best_lambda, newx = prognosis_elastic_net)
predict_elastic_net

# MSE pentru compararea modelelor Lasso, Ridge, Elastic net

set.seed(123)
train_indices <- sample(1:nrow(X), 0.8 * nrow(X))  
X_test <- X[-train_indices, ]
y_train <- Y[train_indices]
y_test <- Y[-train_indices]

# LASSO
lasso_model <- cv.glmnet(X_train, y_train, alpha = 1)
lasso_best <- glmnet(X_train, y_train, alpha = 1, lambda = lasso_model$lambda.min)
lasso_pred <- predict(lasso_best, s = lasso_model$lambda.min, newx = X_test)

# Ridge
ridge_model <- cv.glmnet(X_train, y_train, alpha = 0)
ridge_best <- glmnet(X_train, y_train, alpha = 0, lambda = ridge_model$lambda.min)
ridge_pred <- predict(ridge_best, s = ridge_model$lambda.min, newx = X_test)

# Elastic Net
elastic_net_model <- cv.glmnet(X_train, y_train, alpha = 0.5) 
elastic_net_best <- glmnet(X_train, y_train, alpha = 0.5, lambda = elastic_net_model$lambda.min)
elastic_net_pred <- predict(elastic_net_best, s = elastic_net_model$lambda.min, newx = X_test)

mse <- function(actual, predicted) {
  mean((actual - predicted)^2)
}

mse_lasso <- mse(y_test, lasso_pred)
mse_ridge <- mse(y_test, ridge_pred)
mse_elastic_net <- mse(y_test, elastic_net_pred)

cat("MSE LASSO:", mse_lasso, "\n")
cat("MSE Ridge:", mse_ridge, "\n")
cat("MSE Elastic Net:", mse_elastic_net, "\n")
