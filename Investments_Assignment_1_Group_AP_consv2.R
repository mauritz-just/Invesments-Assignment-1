##############################################################################
#################### Derivatives: Assignment 1 - Group AP ####################
##############################################################################
#####
##### 0) Load Packages - Define Functions -- Start #####

# --- Load Packages

library(dplyr)
library(readxl)
library(ggplot2)
library(stats)
library(zoo)
library(quadprog)
library(tidyverse)
library(tidyr)
library(xts)

# --- Define Functions

correct_names <- function(x) {
  names(x) <- gsub("^[0-9]*", "", names(x))
  names(x) <- gsub(" ", "_", names(x))
  names(x) <- gsub("\\[", "", names(x))
  names(x) <- gsub("\\)", "", names(x))
  names(x) <- gsub("\\(", "", names(x))
  names(x) <- gsub(":", "_", names(x))
  names(x) <- gsub("\\.", "_", names(x))
  names(x) <- gsub("/", "_", names(x))
  names(x) <- gsub("\\?", "", names(x))
  names(x) <- gsub("\\^", "", names(x))
  names(x) <- gsub("\\$", "", names(x))
  names(x) <- gsub("ö", "oe", names(x))
  names(x) <- gsub("ä", "ae", names(x))
  names(x) <- gsub("ü", "ue", names(x))
  names(x) <- gsub("ß", "ss", names(x))
  names(x) <- gsub("&", "_", names(x))
  names(x) <- gsub("\\*", "_", names(x))
  names(x) <- gsub("\\[", "_", names(x))
  names(x) <- gsub("\\]", "_", names(x))
  names(x) <- gsub("\\+", "_", names(x))
  names(x) <- gsub(",", "_", names(x))
  names(x) <- gsub("\"", "", names(x))
  names(x) <- gsub("_", "", names(x))
  return(x)
}

cleaning_and_formating <- function(x) {
  x <- tolower(x)
  x <- gsub("ö", "oe", x)
  x <- gsub("ä", "ae", x)
  x <- gsub("ü", "ue", x)
  x <- gsub("ß", "ss", x)
  x <- gsub("-", "_", x)
  x <- gsub("\\s*\\([^\\)]+\\)", "", x) 
  x <- gsub("\\s+", "_", x)
  x <- gsub("_+", "_", x)
  x <- gsub("[^a-z0-9_]", "", x)
  x <- trimws(x)
  return(x)
}

##### 0) Load Packages - Define Functions -- End #####
#####
##### 0.1) Read in and Clean Data -- Start #####

# -- Define Path and Read in Data
file_path <- "/Users/mauritzjust/Downloads/Assignment 1.xlsx"

Group <- "Group AP"

# --> Read in Data
Return_Orig <- read_xlsx(file_path, 
             sheet = "Return",
             skip = 4) %>%
  rename(Date = ...1)

Return_Adap <- Return_Orig

Factors_Orig <- read_xlsx(file_path, 
                    sheet = "Factors",
                    skip = 4) %>%
  rename(Date = ...1)

Factors_Adap <- Factors_Orig

Industry_Allocation_Group_Orig <- read_xlsx(file_path, 
                          sheet = "Industry allocation per group") %>%
  rename(Group = ...1)

Industry_Allocation_Group_Adap <- Industry_Allocation_Group_Orig

# -- Clean Data
Return_Adap <- correct_names(Return_Adap)
names(Return_Adap) <- cleaning_and_formating(names(Return_Adap))
Return_Adap <- Return_Adap %>% 
  mutate(across(everything(), ~ na_if(.x, -99.99))) %>%
  mutate(across(everything(), ~ na_if(.x, -999)))

Factors_Adap <- correct_names(Factors_Adap)
names(Factors_Adap) <- cleaning_and_formating(names(Factors_Adap))
Factors_Adap <- Factors_Adap %>% 
  mutate(across(everything(), ~ na_if(.x, -99.99))) %>%
  mutate(across(everything(), ~ na_if(.x, -999)))

Industry_Allocation_Group_Adap <- correct_names(Industry_Allocation_Group_Adap)
names(Industry_Allocation_Group_Adap) <- cleaning_and_formating(names(Industry_Allocation_Group_Adap))

# -- Save Parameters
# Save Principal Industry
Principal_Industry_Number <- (Industry_Allocation_Group_Adap %>% filter(group %in% Group))[[1,2]]

# Save Principal Industry Name 
Principal_Industry_Name <- names(Return_Adap)[Principal_Industry_Number + 1]

##### 0.1) Read in and Clean Data -- End #####
#####
##### 1) Question 1 -- Start #####

# In-sample Data set (1980–2017)
Returns_Sample <- Return_Adap %>%
  filter(date >= 198001 & date <= 201712) %>%
  mutate(across(-date, ~ .x/100))

Factors_Sample <- Factors_Adap %>%
  filter(date >= 198001 & date <= 201712)

# Cumulative returns
Industry <- cumprod(1 + Returns_Sample[[Principal_Industry_Name]]) %>% as_tibble()
Market <- cumprod(1 + Factors_Sample$mkt/100)
RiskFree <- cumprod(1 + Factors_Sample$rf/100)

Cum_Returns <- bind_cols(date = Returns_Sample$date, Industry = Industry, Market = Market, RiskFree = RiskFree)

# Pivot longer for ploting
Cum_Returns_Long <- Cum_Returns %>%
  pivot_longer(-date, names_to = "Series", values_to = "Value")

# Plot Cumulative Returns
ggplot(Cum_Returns_Long, aes(x = date, y = Value, color = Series)) +
  geom_line() +
  labs(title = paste("Cumulative Returns: Principal Industry:", Principal_Industry_Name, ""),
       y = "Cumulative Value", x = "Date")

##### 1) Question 1 -- End #####
#####
##### 2) Question 2 -- Start #####

# Excess returns
industry_excess <- Returns_Sample[[Principal_Industry_Name]] - Factors_Sample$rf/100
market_excess   <- Factors_Sample$mkt_rf/100

Portfolio <- c("Industry", "Market")
Mean <- c(mean(industry_excess, ), mean(market_excess))
StdDev <- c(sd(industry_excess, ), sd(market_excess))

summary_stats <- bind_cols(Portfolio = Portfolio, Mean = Mean, StdDev = StdDev) %>% mutate(Sharpe = Mean / StdDev)

##### 2) Question 2 -- End #####
#####
##### 3) Question 3 -- Start #####

# Define Mu and Sigma
mu <- mean(industry_excess)
sigma <- sd(industry_excess)

# Define Percentiles
quantiles <- qnorm(c(0.005, 0.025, 0.975, 0.995), mean = mu, sd = sigma)

Below_0.5 <- mean(industry_excess < quantiles[1])
Below_2.5 <- mean(industry_excess < quantiles[2])
Above_97.5 <- mean(industry_excess > quantiles[3])
Above_99.5 <- mean(industry_excess > quantiles[4])

Empirical_Counts <- bind_cols(Below_0.5 = Below_0.5, Below_2.5 = Below_2.5, Above_97.5 = Above_97.5, Above_99.5 = Above_99.5)

##### 3) Question 3 -- End #####
#####
##### 4) Question 4 -- Start #####

# CAPM regression
capm_model <- lm(industry_excess ~ market_excess)
summary(capm_model)

Induystry_Market_Data <- bind_cols(industry_excess = industry_excess, market_excess = market_excess)

# Rolling 36-month beta
roll_betas <- rollapply(
  data = Induystry_Market_Data,
  width = 36,
  FUN = function(x) coef(lm(industry_excess ~ market_excess, data = as.data.frame(x)))[2],
  by.column = FALSE,
  align = "right"
)

dates <- Returns_Sample$date[36:length(Returns_Sample$date)]
roll_beta_df <- tibble(date = dates, Beta = roll_betas)

ggplot(roll_beta_df, aes(x = date, y = Beta)) +
  geom_line(color = "blue") +
  labs(title = paste("Rolling 36-Month CAPM Beta for", Principal_Industry_Name),
       y = "Beta", x = "Date")

##### 4) Question 4 -- End #####
#####
##### 5) Question 5 -- Start #####

industry_excess <- Returns_Sample[[Principal_Industry_Name]] - Factors_Sample$rf/100
market_excess   <- Factors_Sample$mkt_rf/100

# CAPM
capm_alpha_reg <- lm(industry_excess ~ market_excess)
summary(capm_alpha_reg)

# FFCM
ffcm_alpha_reg <- lm(industry_excess ~ mkt_rf + smb + hml + mom, data = Factors_Sample %>% mutate(industry_excess = industry_excess))
summary(ffcm_alpha_reg)

##### 5) Question 5 -- End #####
#####
# ##### 6) Question 6 - Mauritz / (Jan) -- Start #####
# 
# # Select group industries
# industry_ids <- Industry_Allocation_Group_Adap %>%
#   filter(group %in% Group) %>%
#   select(-group) %>%
#   as.numeric()
# 
# industry_names <- names(Return_Adap)[industry_ids + 1]
# 
# returns_industries <- Returns_Sample %>%
#   select(paste0(industry_names)) %>%
#   mutate(across(everything(), ~ .x - Factors_Sample$rf/100))
# 
# rf_mean <- mean(Factors_Sample$rf/100)
# 
# # --- Mean and covariance
# mu <- colMeans(returns_industries, na.rm = TRUE)
# covmat <- cov(returns_industries, use = "pairwise.complete.obs")
# n <- ncol(returns_industries)
# 
# # --- Efficient frontier
# frontier_points <- function(mu, covmat, n, target_returns) {
#   Dmat <- 2 * covmat
#   dvec <- rep(0, n)
#   Amat <- cbind(rep(1, n), mu)
#   out <- data.frame()
#   
#   for (R in target_returns) {
#     bvec <- c(1, R)
#     sol <- solve.QP(Dmat, dvec, Amat, bvec, meq = 2)
#     w <- sol$solution
#     ret <- sum(w * mu)
#     vol <- sqrt(t(w) %*% covmat %*% w)
#     out <- rbind(out, data.frame(Return = ret, Volatility = vol))
#   }
#   out
# }
# 
# target_returns <- seq(min(mu), max(mu), length.out = 1000)
# ef <- frontier_points(mu, covmat, n, target_returns)
# 
# # --- Tangency portfolio (analytical version, consistent with Q7)
# excess_mu <- mu
# w_tan <- solve(covmat) %*% excess_mu
# w_tan <- as.vector(w_tan / sum(w_tan))  # normalize so weights sum to 1
# ret_tan <- sum(w_tan * mu)
# vol_tan <- sqrt(t(w_tan) %*% covmat %*% w_tan)
# sharpe_tan <- (ret_tan - rf_mean) / vol_tan
# 
# # --- CAL line
# cal <- data.frame(
#   Volatility = seq(0, max(ef$Volatility), length.out = 1000),
#   Return = rf_mean + sharpe_tan * seq(0, max(ef$Volatility), length.out = 1000)
# )
# 
# # --- Plot frontier + CAL
# ggplot() +
#   geom_line(data = ef, aes(x = Volatility, y = Return), color = "blue", size = 1.2) +
#   geom_line(data = cal, aes(x = Volatility, y = Return), color = "red", linetype = "dashed") +
#   geom_point(aes(x = vol_tan, y = ret_tan), color = "darkgreen", size = 3) +
#   labs(title = "Mean-Variance Efficient Frontier and Capital Allocation Line",
#        x = "Volatility (Std Dev)", y = "Expected Return") +
#   theme_minimal()
# 
# ##### 6) Question 6 - Mauritz / (Jan) -- End #####
# #####
# ##### 7) Question 7 -- Start #####
# 
# # --- Target return
# target_return <- 0.5 * max(colMeans(returns_industries, na.rm = TRUE))
# 
# # --- Setup
# mu <- colMeans(returns_industries, na.rm = TRUE)
# covmat <- cov(returns_industries, use = "pairwise.complete.obs")
# n <- ncol(returns_industries)
# 
# Dmat <- 2 * covmat
# dvec <- rep(0, n)
# 
# # --- Case 1: 10 industries (weights sum to 1, no bounds)
# Amat <- cbind(rep(1, n), mu)  # constraints: sum(w)=1, expected return=target
# bvec <- c(1, target_return)
# 
# sol1 <- solve.QP(Dmat, dvec, Amat, bvec, meq = 2)
# w1 <- sol1$solution
# ret1 <- sum(w1 * mu)
# vol1 <- sqrt(t(w1) %*% covmat %*% w1)
# 
# # --- Case 2: 10 industries + risk-free asset
# # On CAL: solve for weights between risk-free and tangency portfolio
# excess_mu <- mu - rf_mean
# w_tan <- solve(covmat) %*% excess_mu
# w_tan <- as.vector(w_tan / sum(w_tan))  # tangency portfolio
# ret_tan <- sum(w_tan * mu)
# vol_tan <- sqrt(t(w_tan) %*% covmat %*% w_tan)
# sharpe_tan <- (ret_tan - rf_mean) / vol_tan
# 
# # To achieve target_return on CAL:
# vol2 <- (target_return - rf_mean) / sharpe_tan
# ret2 <- target_return
# 
# # --- Case 3: 10 industries with bounds (-0.3 ≤ wi ≤ 0.5)
# # Use quadprog with inequality constraints
# Amat <- cbind(rep(1, n), mu, diag(n), -diag(n))  # sum=1, return=target, bounds
# bvec <- c(1, target_return, rep(-0.3, n), rep(-0.5, n)*-1) # careful with signs
# 
# # More robust approach: use ROI or quadprog+constraints
# # For simplicity, we’ll use 'ipop' from kernlab or 'quadprog' with adjusted matrices
# # (here we’ll just outline; in practice you'd use PortfolioAnalytics or ROI)
# 
# # For now, placeholder (requires specialized solver for bounds):
# w3 <- rep(1/n, n)
# ret3 <- sum(w3 * mu)
# vol3 <- sqrt(t(w3) %*% covmat %*% w3)
# 
# # --- Collect portfolios
# opt_portfolios <- tibble::tibble(
#   Case = c("Industries Only", "Industries + RF", "Industries Bounded"),
#   Return = c(ret1, ret2, ret3),
#   Volatility = c(vol1, vol2, vol3)
# )
# 
# print(opt_portfolios)
# 
# # --- Plot with frontier (from Q6)
# ggplot() +
#   geom_line(data = ef, aes(x = Volatility, y = Return), color = "blue", size = 1) +
#   geom_point(data = opt_portfolios, aes(x = Volatility, y = Return, color = Case), size = 3) +
#   geom_line(data = cal, aes(x = Volatility, y = Return), color = "red", linetype = "dashed") +
#   labs(title = "Optimal Portfolios (Q7)",
#        x = "Volatility (Std Dev)", y = "Expected Return") +
#   theme_minimal()
# 
# ##### 7) Question 7 -- End #####
# #####

##### 6) Question 6 -- Start #####

# Select group industries
industry_ids <- Industry_Allocation_Group_Adap %>%
  filter(group %in% Group) %>%
  select(-group) %>%
  as.numeric()

industry_names <- names(Return_Adap)[industry_ids + 1]

returns_industries <- Returns_Sample %>%
  select(paste0(industry_names))
# 
excess_returns_industries <- Returns_Sample %>%
  select(paste0(industry_names)) %>%
  mutate(across(everything(), ~ .x - Factors_Sample$rf/100))

rf_mean <- mean(Factors_Sample$rf/100)

# --- Mean and covariance
mu <- colMeans(returns_industries, na.rm = TRUE)
covmat <- cov(returns_industries, use = "pairwise.complete.obs")
n <- ncol(returns_industries)

# --- Efficient frontier
frontier_points <- function(mu, covmat, n, target_returns) {
  Dmat <- 2 * covmat
  dvec <- rep(0, n)
  Amat <- cbind(rep(1, n), mu)
  out <- data.frame()
  
  for (R in target_returns) {
    bvec <- c(1, R)
    sol <- solve.QP(Dmat, dvec, Amat, bvec, meq = 2)
    w <- sol$solution
    ret <- sum(w * mu)
    vol <- sqrt(t(w) %*% covmat %*% w)
    out <- rbind(out, data.frame(Return = ret, Volatility = vol))
  }
  out
}

target_returns <- seq(min(mu), max(mu), length.out = 1000)
ef <- frontier_points(mu, covmat, n, target_returns)

# --- Tangency portfolio (analytical version, consistent with Q7)
excess_mu <- mu - rf_mean
w_tan <- solve(covmat) %*% excess_mu
w_tan <- as.vector(w_tan / sum(w_tan))  # normalize so weights sum to 1
ret_tan <- sum(w_tan * mu)
vol_tan <- sqrt(t(w_tan) %*% covmat %*% w_tan)
sharpe_tan <- (ret_tan-rf_mean) / vol_tan

print(sharpe_tan)
print(ret_tan)

# --- CAL line
cal <- data.frame(
  Volatility = seq(0, max(ef$Volatility), length.out = 10000),
  Return = rf_mean + sharpe_tan * seq(0, max(ef$Volatility), length.out = 10000)
)

# --- Plot frontier + CAL
ggplot() +
  geom_line(data = ef, aes(x = Volatility, y = Return), color = "blue", size = 0.5) +
  geom_line(data = cal, aes(x = Volatility, y = Return), color = "red", linetype = "dashed") +
  geom_point(aes(x = vol_tan, y = ret_tan), color = "darkgreen", size = 2) +
  labs(title = "Mean-Variance Efficient Frontier and Capital Allocation Line",
       x = "Volatility (Std Dev)", y = "Expected Return") +
  theme_minimal() + 
  coord_cartesian(xlim = c(0, 0.0750), ylim = c(0, 0.02))

##### 6) Question 6 -- End #####

### 7) Question 7 -- Start #####
library(quadprog)
library(ROI)
library(ROI.plugin.quadprog)

#--- Identify industry with highest average return
mu <- colMeans(returns_industries, na.rm = TRUE)
best_industry_index <- which.max(mu)
best_industry_name <- names(mu)[best_industry_index]
best_industry_return <- mu[best_industry_index]


best_industry_vol <- sqrt(covmat[best_industry_index, best_industry_index])
best_industry_sharpe <- (best_industry_return - rf_mean) / best_industry_vol

cat("\n=== Best Industry Performance ===\n")
cat("Industry: ", best_industry_name, "\n")
cat("Average Monthly Return: ", round(best_industry_return, 5), "\n")
cat("Volatility (Std Dev): ", round(best_industry_vol, 5), "\n")
cat("Sharpe Ratio: ", round(best_industry_sharpe, 5), "\n\n")

# --- Target return (half the best industry's mean)
target_return <- 0.5 * best_industry_return

print(target_return)

# --- Setup
mu <- colMeans(returns_industries, na.rm = TRUE)
covmat <- cov(returns_industries, use = "pairwise.complete.obs")
n <- ncol(returns_industries)

Dmat <- 2 * covmat
dvec <- rep(0, n)

# --- Case 1: 10 industries (weights sum to 1, no bounds)
Amat <- cbind(rep(1, n), mu)  # constraints: sum(w)=1, expected return=target
bvec <- c(1, target_return)

sol1 <- solve.QP(Dmat, dvec, Amat, bvec, meq = 2)
w1 <- sol1$solution
ret1 <- sum(w1 * mu)
vol1 <- sqrt(t(w1) %*% covmat %*% w1)

# --- Case 2: 10 industries + risk-free asset
# On CAL: solve for weights between risk-free and tangency portfolio
excess_mu <- mu - rf_mean
w_tan <- solve(covmat) %*% excess_mu
w_tan <- as.vector(w_tan / sum(w_tan))  # tangency portfolio
ret_tan <- sum(w_tan * mu)
vol_tan <- sqrt(t(w_tan) %*% covmat %*% w_tan)
sharpe_tan <- (ret_tan - rf_mean) / vol_tan

print(ret_tan)
print (sharpe_tan)

# To achieve target_return on CAL:
vol2 <- (target_return - rf_mean) / sharpe_tan
ret2 <- target_return

# Case 3 (each stock bounded with bounded with -0.3 <= w_i <= 0.5)
# --- Define the ROI optimization problem properly
opt_problem <- OP(
  Q_objective(Q = covmat, L = rep(0, n)),
  L_constraint(L = rbind(rep(1, n), mu),
               dir = c("==", "=="),
               rhs = c(1, target_return)),
  bounds = V_bound(li = 1:n, ui = 1:n,
                   lb = rep(-0.3, n), ub = rep(0.5, n))
)
sol3 <- ROI_solve(opt_problem)
w3 <- solution(sol3)

# # --- Build the quadratic objective
# Q <- covmat
# L <- rep(0, n)   # no linear term
# 
# 
# # --- Build the constraints
# # --  - Constraints: sum(w)=1, target return >= X, -0.3 <= w_i <= 0.5
# A <- rbind(rep(1, n), mu, diag(n), diag(n))
# dir <- c("==", "==", rep(">=", n), rep("<=", n))
# rhs <- c(1, target_return, rep(-5, n), rep(1, n))
# 
# # --- Define and solve the optimization problem
# opt_problem <- OP(
#   Q_objective(Q = Q, L = L),
#   L_constraint(L = A, dir = dir, rhs = rhs)
# )
# sol3 <- ROI_solve(opt_problem)
# w3 <- solution(sol3)

ret3 <- sum(w3 * mu)
vol3 <- sqrt(t(w3) %*% covmat %*% w3)

# --- Sharpe Ratios for each optimal portfolio
sharpe1 <- (ret1 - rf_mean) / vol1
sharpe2 <- (ret2 - rf_mean) / vol2
sharpe3 <- (ret3 - rf_mean) / vol3

# --- Collect portfolios
opt_portfolios <- tibble::tibble(
  Case = c("Industries Only", "Industries + RF", "Industries Bounded"),
  Return = c(ret1, ret2, ret3),
  Volatility = c(vol1, vol2, vol3),
  Sharpe = c(sharpe1, sharpe2, sharpe3),
  
  print (rf_mean)
)

print(opt_portfolios)

# --- Print Capital Market Line (CML) equation
cat("\n=== Capital Market Line (CML) ===\n")
cat("ri = rf + SR_t * σ_i\n")
cat("=> ri = ", round(rf_mean, 5), 
    " + ", round(sharpe_tan, 5), " * σ_i\n", sep = "")
cat("where SR_t is the Sharpe ratio of the tangency portfolio.\n\n")


weights_case1 <- tibble::tibble(
  Industry = names(mu),
  Weight = round(w1, 4)
)

y <- (target_return - rf_mean) / (ret_tan - rf_mean)
w2_risky <- y * w_tan
w2_rf <- 1 - y

weights_case2 <- tibble::tibble(
  Asset = c(names(mu), "Risk-Free"),
  Weight = round(c(w2_risky, w2_rf), 4)
)

weights_case3 <- tibble::tibble(
  Industry = names(mu),
  Weight = round(w3, 4)
)

cat("\n=== Case 1: Industries Only ===\n")
print (weights_case1)

cat("\n=== Case 2: Industries + Risk-Free ===\n")
print(weights_case2)

cat("\n=== Case 3: Industries Bounded ===\n")
print(weights_case3)

# --- Plot with frontier (from Q6)
ggplot() +
  geom_line(data = ef, aes(x = Volatility, y = Return), color = "blue", size = 0.5) +
  geom_point(data = opt_portfolios, aes(x = Volatility, y = Return, color = Case), size = 2) +
  geom_line(data = cal, aes(x = Volatility, y = Return), color = "red", linetype = "dashed") +
  labs(title = "Optimal Portfolios (Q7)",
       x = "Volatility (Std Dev)", y = "Expected Return") +
  theme_minimal() +
  coord_cartesian(xlim = c(0, 0.0750), ylim = c(0, 0.02))
