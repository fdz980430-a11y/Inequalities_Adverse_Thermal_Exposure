library(lavaan)
library(mediation)

data <- read.csv("regression_vars.csv", header = TRUE)
data_gs <- read.csv("regression_vars_gs.csv", header = TRUE)
data_gn <- read.csv("regression_vars_gn.csv", header = TRUE)

vars_to_scale <- c("ur_diff","ur_cagr","ur_mpavg", "gdp_mpavg", "ti_slope", 
                   "X2001_ur", "gdp_avg", "kndvi_avg", "ntl_avg", 
                   "utci_avg", "pop_avg", "pop_cagr", "gdp_cagr","gdp_diff",
                   "csv_dem", "avg_dem")


data_scaled <- data_gn

data_scaled[vars_to_scale] <- scale(data_gn[vars_to_scale])

covariates <- c("utci_avg", "utci_diff", "pop_avg", "pop_cagr", "csv_dem", "avg_dem")
mediators <- c("loggdp_diff", "kndvi_diff")
outcome <- "ti_slope"
predictor <- "ur_diff"

cov_string <- paste(covariates, collapse = " + ")

# 3. 构建模型
model_updated <- paste0('
  ti_slope ~ c*', predictor, ' + ', cov_string, '
  
  loggdp_diff ~ a1*', predictor, ' + ', cov_string, '
  kndvi_diff ~ a2*', predictor, ' + ', cov_string, '
  
  ti_slope ~ b1*loggdp_diff + b2*kndvi_diff
  
  loggdp_diff ~~ kndvi_diff
  
  ind_gdp   := a1 * b1
  ind_ndvi  := a2 * b2
  total_ind := (a1 * b1) + (a2 * b2)
  diff      := (a1 * b1) - (a2 * b2)
  total     := c + (a1 * b1) + (a2 * b2)
')


fit <- sem(model_updated, data = data_scaled, se = "bootstrap", bootstrap = 1000)

summary(fit, standardize = TRUE, rsquare = TRUE, ci = TRUE)