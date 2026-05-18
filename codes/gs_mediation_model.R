library(mediation)

data <- read.csv("regression_vars.csv", header = TRUE)
data_gs <- read.csv("regression_vars_gs.csv", header = TRUE)
data_gn <- read.csv("regression_vars_gn.csv", header = TRUE)


vars_to_scale <- c("ur_diff","ur_cagr","ur_mpavg", "gdp_mpavg", "ti_slope", 
                   "X2001_ur", "gdp_avg", "kndvi_avg", "ntl_avg", 
                   "utci_avg", "pop_avg", "pop_cagr", "gdp_cagr","gdp_diff",
                   "csv_dem", "avg_dem")

data_scaled <- data_gs

data_scaled[vars_to_scale] <- scale(data_gs[vars_to_scale])

cat("avg and std：\n")
print(round(colMeans(data_scaled[vars_to_scale]), 4))
print(round(apply(data_scaled[vars_to_scale], 2, sd), 4))

#（Model M1）：ur_diff → gdp
model_m1 <- lm(loggdp_diff ~ ur_diff + 
                 utci_avg + utci_diff + pop_avg + pop_cagr + csv_dem + avg_dem, 
               data = data_scaled)
summary(model_m1)

#（Model M2）：ur_diff → kndvi
model_m2 <- lm(kndvi_diff ~ ur_diff +  
                 utci_avg + utci_diff + pop_avg + pop_cagr + csv_dem + avg_dem, 
               data = data_scaled)
summary(model_m2)


#（Model Y）：ur_diff → gdp/kndvi → ti_slope
model_y <- lm(ti_slope ~ ur_diff + loggdp_diff + kndvi_diff +
                utci_avg + utci_diff + pop_avg + pop_cagr + csv_dem + avg_dem,  
              data = data_scaled)

summary(model_y)

# ============================================
# 3. 运行中介效应分析
# ============================================

results <- mediate(model_m2, model_y, 
                   treat = "ur_diff", 
                   mediator = "kndvi_diff", 
                   boot = TRUE, 
                   sims = 1000,           # 建议增加到 5000 次
                   conf.level = 0.90)

# 查看结果
summary(results, conf.level = 0.90)

# 绘图
plot(results)

