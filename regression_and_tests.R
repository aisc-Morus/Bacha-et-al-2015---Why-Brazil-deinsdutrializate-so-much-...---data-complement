# Load required packages
library(tidyverse)      # For data manipulation
library(readxl)         # For reading Excel files
library(estimatr)       # For robust IV estimation
library(kableExtra)     # For LaTeX table styling
library(gt)             # For table formatting
library(ggpubr)         # For arranging ggplots
library(relaimpo)       # For Shapley Value Regression
library(patchwork)      # For plot grids
library(magrittr)       # For additional pipes

# Load custom helper functions
source("helper_functions.R")

# Read in the data from Excel, skipping the first row and filtering for years up to 2022
data <- read_xlsx("data.xlsx", skip = 1, sheet = "MachineReadable") %>% 
  filter(year <= 2022)

data %<>% mutate(rer_1 = case_when(year <= 2002 ~ rer,
                                   T ~ 0),
                 rer_2 = case_when(year>2002 & year <= 2011 ~ rer,
                                   T ~ 0),
                 rer_3 = case_when(year > 2011 ~ rer,
                                   T ~ 0))

#################################
#### First Stage Regressions ####
#################################

# First-stage regression with RER as the dependent variable (used in Table 1)
first_stage_rer <- lm(data = data,
                       formula = rer ~ rbdi + tot + d_managed + d_lula + d_covid)

# First-stage regression with REER as the dependent variable (used in Table B1)
first_stage_reer <- lm(data = data,
                            formula = reer ~ rbdi + tot + d_managed + d_lula + d_covid)

##################################
#### Second Stage Regressions ####
##################################

l = 3

# Note: We remove the second-stage regression that uses TOT as a regressor.
# Instead, we estimate two IV regressions:
#   (i) one using the 3rd lag of the RER as the endogenous variable (for Table 1)
#   (ii) one using the 3rd lag of the REER as the endogenous variable (for Table B1)

# Second-stage IV regression with RER (Table 1, Column 2)
second_stage_rer <- estimatr::iv_robust(
  data = data,
  formula = ind_brazil_constant ~ 
    lag(ind_brazil_constant, 1) + 
    lag(ind_brazil_constant, 2) + 
    gdp_pc_index +
    gdp_pc_index_sq +
    time_trend + 
    as.factor(quarter) + 
    lag(rer, l) | 
    lag(ind_brazil_constant, 1) + 
    lag(ind_brazil_constant, 2) + 
    gdp_pc_index +
    gdp_pc_index_sq +
    time_trend + 
    as.factor(quarter) + 
    lag(tot, l) + 
    lag(rbdi, l) + 
    lag(d_managed, l) + 
    lag(d_lula, l) + 
    lag(d_covid, l)
)

# Second-stage IV regression with RER, without time trend (Table 1, Column 3)
second_stage_rer_2 <- estimatr::iv_robust(
  data = data,
  formula = ind_brazil_constant ~ 
    lag(ind_brazil_constant, 1) + 
    lag(ind_brazil_constant, 2) + 
    gdp_pc_index +
    gdp_pc_index_sq +
    as.factor(quarter) + 
    lag(rer, l) | 
    lag(ind_brazil_constant, 1) + 
    lag(ind_brazil_constant, 2) + 
    gdp_pc_index +
    gdp_pc_index_sq +
    as.factor(quarter) + 
    lag(tot, l) + 
    lag(rbdi, l) + 
    lag(d_managed, l) + 
    lag(d_lula, l) + 
    lag(d_covid, l)
)

# Second-stage IV regression with RER (Table 1, Column 2)
second_stage_reer <- estimatr::iv_robust(
  data = data,
  formula = ind_brazil_constant ~ 
    lag(ind_brazil_constant, 1) + 
    lag(ind_brazil_constant, 2) + 
    gdp_pc_index +
    gdp_pc_index_sq +
    time_trend + 
    as.factor(quarter) + 
    lag(reer, l) | 
    lag(ind_brazil_constant, 1) + 
    lag(ind_brazil_constant, 2) + 
    gdp_pc_index +
    gdp_pc_index_sq +
    time_trend + 
    as.factor(quarter) + 
    lag(tot, l) + 
    lag(rbdi, l) + 
    lag(d_managed, l) + 
    lag(d_lula, l) + 
    lag(d_covid, l)
)

####################################
#### Define Coefficient Mapping ####
####################################

# Create a single coefficient renaming vector for all tables
coef_map <- c(
  "(Intercept)"                 = "Constant",
  "tot"                         = "Terms of Trade",
  "rbdi"                        = "Real Broad Dollar Index",
  "d_managed"                   = "Dummy Managed",
  "d_lula"                      = "Dummy Lula",
  "d_covid"                     = "Dummy Covid",
  "lag(ind_brazil_constant, 1)" = "1st Lag - Industrialization Rate", 
  "lag(ind_brazil_constant, 2)" = "2nd Lag - Industrialization Rate",
  "lag(rer, l)"                 = "3rd Lag - Fitted RER",
  "lag(reer, l)"                = "3rd Lag - Fitted REER",
  "gdp_pc_index"                = "GDP p.c.",
  "gdp_pc_index_sq"             = "GDP p.c. squared",
  "time_trend"                  = "Time Trend",
  "as.factor(quarter)1"         = "1st Quarter",
  "as.factor(quarter)2"         = "2nd Quarter",
  "as.factor(quarter)3"         = "3rd Quarter",
  "as.factor(quarter)4"         = "4th Quarter"
)

#############################
#### Create LaTeX Tables ####
#############################

# Table 1: For the RER-based models
# Define a label row to display column headings in the table
label_row <- data.frame("estimate" = "",
                        "RER"      = "(1)", 
                        "1"        = "(2)",
                        "2"        = "(3)")

attr(label_row, "position") <- 0

options("modelsummary_format_numeric_latex" = "plain")

table_1 <- modelsummary::modelsummary(
  models = list(
    "RER"       = first_stage_rer,
    "Ind. Rate" = second_stage_rer,
    "Ind. Rate" = second_stage_rer_2
  ),
  coef_map  = coef_map,
  fmt       = "%.4f",                       # Four decimals
  stars     = TRUE,                         # Include significance stars
  statistic = "p.value",                    # Report p-values in parentheses
  add_rows  = label_row,                    # Add the custom label row
  note      = "P-Values between parentheses.",
  output    = "latex",                      # Generate LaTeX output
  gof_omit  = "AIC|BIC|Log|F",              # Omit unneeded goodness-of-fit stats
  escape    = TRUE                          # Escape special LaTeX characters
) %>% 
  kable_styling(latex_options = c("HOLD_position"))

# Save Table 1 to file
cat(table_1, file = "output/table_1.tex")

# Table B1: For the REER-based models
label_row_b1 <- data.frame("estimate" = "",
                           "REER"     = "(1)",
                           "1"        = "(2)")

attr(label_row_b1, "position") <- 0

table_b1 <- modelsummary::modelsummary(
  models = list(
    "REER"      = first_stage_reer,
    "Ind. Rate" = second_stage_reer
  ),
  coef_map  = coef_map,
  stars     = TRUE,
  statistic = "p.value",
  add_rows  = label_row_b1,
  note      = "P-Values between parentheses.",
  output    = "latex",
  gof_omit  = "AIC|BIC|Log|F",
  escape    = TRUE
) %>% 
  kable_styling(latex_options = c("HOLD_position"))

# Save Table B1 to file
cat(table_b1, file = "output/table_b1.tex")

############################
#### ACF and PACF Plots ####
############################

# Define plot dimensions and text properties
widthcf <- 16   # Plot width in centimeters
heightcf <- 5   # Plot height in centimeters
fontsize <- 12  # Font size for plot text
font <- "LM Roman 10"  # Font family

# Create ACF plot for the residuals from the RER-based second stage IV regression
acf_rer <- forecast::ggAcf(second_stage_rer$ei.iv, lwd = 3) +
  theme(text = element_text(family = font, size = fontsize)) +
  ylab("ACF") + 
  xlab("Lag") + 
  theme_bw() + 
  ggtitle("") + 
  labs(caption = "Lagged Real Exchange Rate as Regressor") + 
  scale_y_continuous(breaks = seq(-1, 1, by = 0.1)) + 
  scale_x_continuous(breaks = seq(0, 20, by = 1))

# Save the ACF plot as a PNG file
ggsave(acf_rer, width = widthcf, height = heightcf, units = "cm",
       filename = "output/figA1.png")

# Create PACF plot for the residuals from the RER-based second stage IV regression
pacf_rer <- forecast::ggPacf(second_stage_rer$ei.iv, lwd = 3) +
  theme(text = element_text(family = font, size = fontsize)) +
  ylab("PACF") + 
  xlab("Lag") + 
  theme_bw() +
  ggtitle("") +
  labs(caption = "Lagged Real Exchange Rate as Regressor") +
  scale_y_continuous(breaks = seq(-1, 1, by = 0.1)) +
  scale_x_continuous(breaks = seq(0, 20, by = 1))

# Save the PACF plot as a PNG file
ggsave(pacf_rer, width = widthcf, height = heightcf, units = "cm", 
       filename = "output/figA2.png")

########################
#### Ljung-Box Test ####
########################

# Perform Ljung-Box test on the residuals from the RER-based second stage IV regression
lb_cons_rer <- Box.test(second_stage_rer$ei.iv, lag = 10, type = "Ljung", fitdf = 2)
# Change the object class for custom table formatting
class(lb_cons_rer) <- "customhtest"

# Create a LaTeX table for the Ljung-Box test result
ljung_box <- modelsummary(models    = list("Ind. Rate (RER)" = lb_cons_rer),
                          statistic = "p.value", 
                          output    = "latex", 
                          title     = "Ljung-Box Test",
                          note      = "P-values under coefficients.",
                          escape    = TRUE) %>%  
  kable_styling(latex_options = c("HOLD_position"))

# Save the Ljung-Box test table to file
cat(ljung_box, file = "output/table_a1.tex")

##########################################
#### Engle-Granger Cointegration Test ####
##########################################

# Perform the Engle-Granger (ADF) test on the residuals from the first-stage RER regression
eg_test_rer <- urca::ur.df(y = ts(first_stage_rer$residuals),
                           selectlags = "BIC",
                           type = "none")

# Perform the Engle-Granger (ADF) test on the residuals from the RER-based second stage IV regression
eg_test_cons_rer <- urca::ur.df(y = ts(second_stage_rer$ei.iv),
                                selectlags = "BIC",
                                type = "none")

# Create a LaTeX table for the Engle-Granger test results
engle_granger <- modelsummary::modelsummary(
  models = list("RER"             = eg_test_rer,
                "Ind. Rate (RER)" = eg_test_cons_rer),
  estimate  = "estimate", 
  statistic = "p.value",
  coef_map  = c("z.lag.1" = "Test Statistic"),  # Rename the test statistic coefficient
  title     = "Engle-Granger Tests",
  note      = "P-values under coefficients.",
  output    = "latex",
  escape    = TRUE
) %>%  
  kable_styling(latex_options = c("HOLD_position"))

# Save the Engle-Granger test table to file
cat(engle_granger, file = "output/table_a2.tex")


##################################
## Relative Importance Analysis ##
##################################

library(relaimpo)
library(patchwork)

# Define the structural formula (same regressors as in the IV regression)
formula_structural <- ind_brazil_constant ~ 
  lag(ind_brazil_constant, 1) + 
  lag(ind_brazil_constant, 2) + 
  gdp_pc_index +
  gdp_pc_index_sq +
  time_trend + 
  as.factor(quarter) + 
  lag(first_stage_rer$fitted.values, 3)

# Fit the OLS model with the structural formula (for relative importance purposes)
ols_model <- lm(formula_structural, data = data)

# Compute relative importance measures using the LMG method (Shapley Value Decomposition)
# Setting rela = TRUE scales the contributions to percentages (summing to 100)
rel_imp <- calc.relimp(ols_model, type = "lmg", rela = TRUE)
shapley_values <- rel_imp$lmg  # This is a named vector of contributions in percent

# Define a mapping from the raw coefficient names to prettier labels.
coef_map <- c(coef_map,
  "lag(first_stage_rer$fitted.values, 3)" = "3rd Lag - Fitted RER",
  "as.factor(quarter)" = "Quarter Dummies"
)

# Rename the predictors using the mapping (if a predictor is not in coef_map, leave its name unchanged)
pretty_names <- sapply(names(shapley_values), function(x) {
  if(x %in% names(coef_map)) { coef_map[x] } else { x }
})
names(shapley_values) <- pretty_names

# Create a data frame for plotting
df_shapley <- data.frame(Variable = names(shapley_values),
                         Contribution = 100*as.numeric(shapley_values))

# Plot 1: Full predictor set
plot_full <- ggplot(df_shapley, aes(x = reorder(Variable, Contribution), y = Contribution)) +
  geom_bar(stat = "identity", fill = "skyblue") +
  coord_flip() +
  labs(title = "Full Predictors' pool",
       x     = "Predictor",
       y     = "Relative Importance (%)") +
  theme_minimal() +
  theme(legend.position = "bottom",
        plot.title   = element_text(size = rel(0.8)),
        axis.title.x = element_text(size = rel(0.8)),
        axis.title.y = element_text(size = rel(0.8)))

# ---------------------------
# Create a second plot by filtering out:
#  (i) Variables that contain "lag(ind_brazil_constant," (the BR Ind. Rate lags)
#  (ii) Variables that contain "as.factor(quarter)" (quarter dummies)
# Then rescale the remaining contributions so that they sum to 100%

# Determine which predictors to keep
filter_idx <- !grepl("Industrialization", names(shapley_values)) & 
  !grepl("Quarter", names(shapley_values))
shapley_values_filtered <- shapley_values[filter_idx]

# Rescale the contributions to sum to 100%
shapley_values_filtered_rescaled <- 100 * shapley_values_filtered / sum(shapley_values_filtered)

# Create a data frame for the filtered contributions
df_shapley_filtered <- data.frame(Variable = names(shapley_values_filtered_rescaled),
                                  Contribution = as.numeric(shapley_values_filtered_rescaled))

# Plot 2: Filtered predictors only
plot_filtered <- ggplot(df_shapley_filtered, aes(x = reorder(Variable, Contribution), y = Contribution)) +
  geom_bar(stat = "identity", fill = "coral") +
  coord_flip() +
  labs(title = "Restricted Predictors' pool",
       x     = "Predictor",
       y     = "Relative Importance (%)") +
  theme_minimal() +
  theme(legend.position = "bottom",
        plot.title   = element_text(size = rel(0.8)),
        axis.title.x = element_text(size = rel(0.8)),
        axis.title.y = element_text(size = rel(0.8)))

# Arrange the two plots vertically

plot_full / plot_filtered


ggsave(plot_full / plot_filtered, width = widthcf, height = 2.5*heightcf, units = "cm", 
                                filename = "output//fig7.png", dpi = 1400)

