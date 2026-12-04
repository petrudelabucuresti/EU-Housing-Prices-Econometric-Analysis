# Instalarea pachetelor necesare
PackageNames <- c("tidyverse","gplots","plm","readxl","foreign","lmtest")
for(i in PackageNames){
  if(!require(i, character.only = T)){
    install.packages(i, dependencies = T)
    require(i, character.only = T)
  }
}

# 1. Configurarea setului de date
# Citirea datelor din fisier
data <- read_excel("D:/Anul 3/Econometrie/Proiect Econometrie Petru/proiect-dataset-panel.xlsx")

#Redenumirea coloanelor
names(data)[names(data) == "EU Countries"] <- "EU_countries"
names(data)[names(data) == "House Price Index (Reference 2015 = 100)"] <- "House_Price_Index"
names(data)[names(data) == "HICP Inflation rate (%)"] <- "HICP_Inflation_rate"
names(data)[names(data) == "Unemployment rate (Percentage of labour force)"] <- "Unemployment_rate"
names(data)[names(data) == "Government revenue from property tax (million euro)"] <- "Government_revenue_from_property_tax"
names(data)[names(data) == "Harmonised long-term interest rates for a term to maturity of ~10 years"] <- "Harmonised_long_term_interest_rates"
names(data)[names(data) == "Income tax + social contributions rate (%)"] <- "Income_tax_Social_contributions"
names(data)[names(data) == "Median household net income (euro)"] <- "Median_household_net_income"
names(data)[names(data) == "Rate of total population change (%)"] <- "Rate_of_total_population_change"

# Eliminarea coloanelor redundante
data <- data[, !grepl("^\\.\\.\\.", names(data))]


# Crearea structurii de tip panel
pd.df <- pdata.frame(data, index = c("EU_countries", "Years"), drop.index = TRUE)
summary(pd.df)

# Explorarea heterogeneitatii in sectiunea transversala
# Graficul traseaza un interval de incredere de 95% in jurul mediilor
# Tari cu rata  mare si tari cu rata mica => avem heterogeneitate transversala()
# dar mai mica decat in cazul heterogeneitatii temporale
plotmeans(House_Price_Index ~ EU_countries, main = 'Heterogeneitate in randul tarilor', data = data)


# Explorarea heterogeneitatii in sectiunea temporala
# Ani cu rata foarte mare si ani cu rata foarte mica => avem heterogeneitate temporala, 
plotmeans(House_Price_Index ~ Years, main = 'Heterogeneitate in timp', data = data)
#Se pare din grafic heterogenitatea temporala este mai mare(s-ar putea sa facem testul cu efecte random)

# Model OLS - regresie liniară clasică
# Specificarea modelului
ols <- lm(House_Price_Index ~ `HICP_Inflation_rate` + `Unemployment_rate` + 
            `Government_revenue_from_property_tax` + `Income_tax_Social_contributions`+
            `Median_household_net_income`+
            `Rate_of_total_population_change`+
            `Harmonised_long_term_interest_rates`, data = data)

summary(ols)# Sumar modelului

# Model OLS - fara variabile nesemnificative
ols <- lm(House_Price_Index ~ `HICP_Inflation_rate` + `Unemployment_rate` + 
            `Government_revenue_from_property_tax` , data = data)
summary(ols)

# Valorile estimate (fitted values)
yhat <- ols$fitted.values

# Graficul relației între o variabilă explicativă și variabila dependentă
ggplot(data, aes(x = `HICP_Inflation_rate`, y = House_Price_Index)) +
  geom_point() +  # Punctele observațiilor
  geom_smooth(method = 'lm', se = FALSE, color = "blue") +  # Linie de regresie
  labs(title = "Regresia liniei pe HICP Inflation rate",
       x = "HICP Inflation rate (%)",
       y = "House Price Index") +
  theme_bw()

# Model FE (cu efecte fixe)
fe_model <- plm(House_Price_Index ~ `HICP_Inflation_rate` +
                  `Unemployment_rate` +
                  `Government_revenue_from_property_tax` +
                  `Harmonised_long_term_interest_rates`,
                data = pd.df, model = "within")
summary(fe_model)

# Model FE (cu efecte fixe)  fara variabile nesemnificative
fe_model <- plm(House_Price_Index ~ `HICP_Inflation_rate` +
                  `Harmonised_long_term_interest_rates`,
                data = pd.df, model = "within")
summary(fe_model)

# Testul F pentru compararea modelelor (FE vs OLS)
# H0: Modelul cu efecte fixe este mai adecvat (fixed effects)
# H1: Modelul OLS este mai adecvat
pFtest(fe_model,ols)

# Model cu efecte aleatorii RE (random effects)
re_model <- plm(House_Price_Index ~ `HICP_Inflation_rate` +
                  `Harmonised_long_term_interest_rates`,
                data = pd.df, model = "random")
summary(re_model)
#testul Hausman
phtest(fe_model,re_model)
# In urma testului Hausmann am decis sa utilizam modelul FE

# Testarea efectelor fixe in timp
fixed_time <- plm(
  House_Price_Index ~ HICP_Inflation_rate + Harmonised_long_term_interest_rates + factor(Years),
  data = data,
  index = c("EU_countries", "Years"),
  model = "within"
)
#Testul F pentru efectele fixe în timp
pFtest(fixed_time, fe_model)
# Test Breusch-Pagan pentru efectele fixe în timp
plmtest(fe_model, effect = "time", type = "bp")


########################################################
#Testarea modelelor

fe_model01 <- plm(House_Price_Index ~ `HICP_Inflation_rate` +
                  `Harmonised_long_term_interest_rates`,
                data = pd.df, model = "within")
summary(fe_model01)


fe_model02 <- plm(House_Price_Index ~ `HICP_Inflation_rate` ,
                data = pd.df, model = "within")
summary(fe_model02)


fe_model03 <-plm(House_Price_Index ~ `Harmonised_long_term_interest_rates`,
                 data = pd.df, model = "within")
summary(fe_model03)

fe_model04 <-plm(House_Price_Index ~ `HICP_Inflation_rate`+
                   `Harmonised_long_term_interest_rates`+
                   `Government_revenue_from_property_tax` ,
                 data = pd.df, model = "within")
summary(fe_model04)


##############################################

#Aflarea modelelor cu cea mai mare bonitate
# Setul de variabile explicative
all_vars <- c("Unemployment_rate",
              "Government_revenue_from_property_tax",
              "`Income_tax_Social_contributions`",
              "`Median_household_net_income`",
              "`Rate_of_total_population_change`",
              "Harmonised_long_term_interest_rates")

# Variabila obligatorie
mandatory_var <- "HICP_Inflation_rate"

# lista pentru stocarea rezultatelor
results <- list()

# Generează toate combinațiile de variabile explicative
for (i in 0:length(all_vars)) {
  combinations <- combn(all_vars, i, simplify = TRUE)
  
  # Iterarea prin combinațiile generate:
  for (j in 1:ncol(combinations)) {
    
    # Construcția formulei pentru regresie
    vars <- c(mandatory_var, combinations[, j])
    formula <- as.formula(paste("House_Price_Index ~", paste(vars, collapse = " + ")))
    
    # Crearea Modelului FE  
    model <- plm(formula, data = pd.df, model = "within")
    summary_model <- summary(model)
    
    #  Salvarea rezultatelor
    results[[paste("Model_FE", length(results) + 1, sep = "_")]] <- list(
      formula = formula,
      model = model,
      summary = summary_model,
      r_squared = summary_model$r.squared[1],
      adj_r_squared = summary_model$r.squared[2]
    )
  }
}

# Analiza rezultatelor
# Sortare pe baza lui R^2 ajustat
results_sorted <- results[order(sapply(results, function(x) x$adj_r_squared), decreasing = TRUE)]

#Afiseaza summarise(model) in functie de adj R squared, pentru modele care au numai variabile semnificative
for (i in 1:length(results_sorted)) {
  # Extrage sumarul modelului curent
  summary_model <- results_sorted[[i]]$summary
  
  # Extrage valorile p-value
  p_values <- summary_model$coefficients[, 4]  # Al patrulea element este p-value
  
  # Exclude interceptul (dacă există) și verifică semnificația
  significant <- all(p_values[-1] < 0.1)  # Excludem interceptul și verificăm p-value
  
  if (significant) {
    cat("Model", i, ":\n")
    cat("Formula:", paste(deparse(results_sorted[[i]]$formula), collapse = " "), "\n\n")
    
    # Afișează sumarul complet al modelului
    #print(summary_model)
    
    # Testul pentru interceptul în cadrul efectelor fixe (verifică dacă interceptul este semnificativ)
    cat("Testul pentru interceptul în cadrul efectelor fixe:\n")
    intercept_test <- within_intercept(results_sorted[[i]]$model)
    print(intercept_test)
    
    # Teste de dependență transversală (cross-sectional dependence)
    cat("Testele de dependență transversală:\n")
    pcd_lm <- pcdtest(results_sorted[[i]]$model, test = "lm")
    pcd_cd <- pcdtest(results_sorted[[i]]$model, test = "cd")
    print(pcd_lm)
    print(pcd_cd)
    
    # Testul Breusch-Godfrey pentru autocorelare în panel data
    cat("Testul Breusch-Godfrey pentru autocorelare în panel data:\n")
    pbg_chisq <- pbgtest(results_sorted[[i]]$model, order = 1, type = 'Chisq')
    pbg_f <- pbgtest(results_sorted[[i]]$model, order = 1, type = 'F')
    print(pbg_chisq)
    print(pbg_f)
    
    # Testarea heteroscedasticității (testul Breusch-Pagan)
    cat("Testul heteroscedasticității:\n")
    bptest_res <- bptest(results_sorted[[i]]$model, studentize = FALSE)
    print(bptest_res)
    
    # Testarea normalității reziduurilor (testul Jarque-Bera)
    cat("Testul normalității reziduurilor:\n")
    jb_res <- jarque.bera.test(results_sorted[[i]]$model$residuals)
    print(jb_res)
    
    cat("\n=========================\n\n")
  }
}

# Vizualizarea formulelor cu R^2 ajustat cel mai mare

#afiseaza in functie de adj R squared
#for (i in 1:10) {
#  formula_str <- paste(deparse(results_sorted[[i]]$formula), collapse = " ")
#  cat("Model", i, ":", formula_str, "\n")
#  cat("Adj. R^2:", results_sorted[[i]]$adj_r_squared, "\n\n")
#}

#Afiseaza summarise(model) in functie de adj R squared
# for (i in 1:10) {
#   cat("Model", i, ":\n")
#   cat("Formula:", paste(deparse(results_sorted[[i]]$formula), collapse = " "), "\n\n")
# 
#   # Afiseaza sumarul complet al modelului
#   print(results_sorted[[i]]$summary)
# 
#   cat("\n=========================\n\n")
# }




