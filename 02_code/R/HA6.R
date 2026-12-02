# Libraries
library(dplyr)


# ---- US Market Data ----

# Import monthly stock and market data
monthly_cleaned <- read.csv(
  "01_data/cleaned/data_cleaned_monthly_HA2-6.csv"
)

monthly_cleaned$Date <- as.Date(monthly_cleaned$Date)


# ---- Define Market Column ----

# Market index
market_col <- "S.P.500.COMPOSITE...TOT.RETURN.IND"


## ---- exercise-3 ----
# Exercise 3

# Calculate monthly simple market returns
data_3 <- monthly_cleaned %>%
  arrange(Date) %>%
  mutate(
    Market_Return = .data[[market_col]] /
      lag(.data[[market_col]]) - 1
  ) %>%
  filter(
    Date >= as.Date("2011-01-01"),
    Date <= as.Date("2021-12-31")
  )

# Treat simple returns as levels
levels_3 <- data_3$Market_Return

# Calculate first differences
innovations_3 <- diff(levels_3)

# Number of innovations
n_3 <- length(innovations_3)

# Estimate drift and demean innovations
drift_3 <- mean(innovations_3)

demeaned_3 <- innovations_3 - drift_3

# Unbiased one-period variance
variance_1_3 <- sum(demeaned_3^2) / (n_3 - 1)

# Define investment horizons
horizons_3 <- 2:12

# Create results table
results_3 <- data.frame(
  Horizon = horizons_3,
  Variance_Ratio = NA_real_,
  Standard_Error = NA_real_,
  Z_Statistic = NA_real_,
  P_Value = NA_real_
)

# Calculate variance ratios for each horizon
for (q in horizons_3) {
  
  # Calculate overlapping q-period changes
  changes_q_3 <- diff(levels_3, lag = q)
  
  # Unbiased variance estimator adjustment
  m_3 <- q * (n_3 - q + 1) * (1 - q / n_3)
  
  # Calculate q-period variance
  variance_q_3 <- sum(
    (changes_q_3 - q * drift_3)^2
  ) / m_3
  
  # Calculate variance ratio
  vr_3 <- variance_q_3 / variance_1_3
  
  # Calculate heteroskedasticity-robust variance
  theta_3 <- 0
  
  for (j in 1:(q - 1)) {
    
    delta_3 <- sum(
      demeaned_3[(j + 1):n_3]^2 *
        demeaned_3[1:(n_3 - j)]^2
    ) / sum(demeaned_3^2)^2
    
    theta_3 <- theta_3 +
      (2 * (q - j) / q)^2 * delta_3
  }
  
  # Robust standard error
  se_3 <- sqrt(theta_3)
  
  # Calculate test statistic
  z_3 <- (vr_3 - 1) / se_3
  
  # Calculate two-sided p-value
  p_3 <- 2 * pnorm(-abs(z_3))
  
  # Store results
  results_3[q - 1, 2:5] <- c(
    vr_3,
    se_3,
    z_3,
    p_3
  )
}

# Evaluate significance at the 5% level
results_3$Decision <- ifelse(
  results_3$P_Value < 0.05,
  "Rejected",
  "Not rejected"
)

# Results
print(results_3)


## ---- exercise-4 ----
# Exercise 4

# Define Macaulay durations
durations_4 <- c(A = 5, B = 10, C = 12)

# Define target portfolio duration
target_duration_4 <- 9

# Define constraints
constraints_4 <- c(1, target_duration_4)

# Portfolio 1: Bonds A and B
matrix_AB_4 <- rbind(
  c(1, 1),
  durations_4[c("A", "B")]
)

weights_AB_4 <- solve(
  matrix_AB_4,
  constraints_4
)

# Portfolio 2: Bonds A and C
matrix_AC_4 <- rbind(
  c(1, 1),
  durations_4[c("A", "C")]
)

weights_AC_4 <- solve(
  matrix_AC_4,
  constraints_4
)

# Portfolio 3: Bonds B and C
matrix_BC_4 <- rbind(
  c(1, 1),
  durations_4[c("B", "C")]
)

weights_BC_4 <- solve(
  matrix_BC_4,
  constraints_4
)

# Combine portfolio weights
weights_4 <- rbind(
  c(weights_AB_4, 0),
  c(weights_AC_4[1], 0, weights_AC_4[2]),
  c(0, weights_BC_4)
)

colnames(weights_4) <- c("A", "B", "C")

# Calculate portfolio durations
portfolio_durations_4 <- as.numeric(
  weights_4 %*% durations_4
)

# Sum the weights of bond C
sum_weight_C_4 <- sum(weights_4[, "C"])

# Create results table
results_4 <- data.frame(
  Portfolio = c("A + B", "A + C", "B + C"),
  Bond_A = weights_4[, "A"] * 100,
  Bond_B = weights_4[, "B"] * 100,
  Bond_C = weights_4[, "C"] * 100,
  Duration = portfolio_durations_4
)

# Results
print(results_4)
print(sum_weight_C_4)


## ---- exercise-5 ----
# Exercise 5

# Define bond parameters
face_value_5 <- 100
coupon_rate_5 <- 0.0145
coupon_5 <- face_value_5 * coupon_rate_5

# Define observed yields
yields_5 <- c(
  0.01450,
  0.01341,
  0.01925,
  0.01802,
  0.02500
)

# Define remaining maturities
maturities_5 <- c(5, 4.75, 4.50, 4.25, 4)

# Define bond pricing function
bond_price_5 <- function(yield, maturity) {
  
  # Determine remaining payment dates
  payment_times <- seq(
    from = maturity,
    to = 0.01,
    by = -1
  )
  
  # Define future cash flows
  cash_flows <- rep(coupon_5, length(payment_times))
  
  # Add principal repayment at maturity
  cash_flows[1] <- cash_flows[1] + face_value_5
  
  # Discount future cash flows
  sum(cash_flows / (1 + yield)^payment_times)
}

# Calculate bond prices
prices_5 <- numeric(length(yields_5))

for (i in seq_along(yields_5)) {
  
  prices_5[i] <- bond_price_5(
    yields_5[i],
    maturities_5[i]
  )
}

# Define quarterly coupon payments
coupon_payments_5 <- c(0, 0, 0, coupon_5)

# Calculate quarterly returns
returns_5 <- (
  prices_5[2:5] + coupon_payments_5
) / prices_5[1:4] - 1

# Calculate arithmetic average quarterly return
mean_return_5 <- mean(returns_5)

# Create results table
results_5 <- data.frame(
  Period = c(
    "December (Initial)",
    "March",
    "June",
    "September",
    "December"
  ),
  Yield = yields_5 * 100,
  Maturity = maturities_5,
  Price = prices_5,
  Coupon = c(0, coupon_payments_5),
  Return = c(NA, returns_5 * 100)
)

# Results
print(results_5)
print(mean_return_5)


## ---- exercise-6 ----
# Exercise 6

# Calculate quarterly yield changes
yield_changes_6 <- diff(yields_5)

# Store duration and convexity values
macaulay_6 <- numeric(4)
modified_6 <- numeric(4)
convexity_6 <- numeric(4)

# Calculate duration and convexity at the beginning
# of each quarter
for (i in 1:4) {
  
  yield_6 <- yields_5[i]
  maturity_6 <- maturities_5[i]
  
  # Determine remaining payment dates
  payment_times_6 <- seq(
    from = maturity_6,
    to = 0.01,
    by = -1
  )
  
  # Define future cash flows
  cash_flows_6 <- rep(
    coupon_5,
    length(payment_times_6)
  )
  
  # Add principal repayment
  cash_flows_6[1] <- cash_flows_6[1] + face_value_5
  
  # Calculate present values
  pv_6 <- cash_flows_6 /
    (1 + yield_6)^payment_times_6
  
  price_6 <- sum(pv_6)
  
  # Calculate Macaulay duration
  macaulay_6[i] <- sum(
    payment_times_6 * pv_6
  ) / price_6
  
  # Calculate modified duration
  modified_6[i] <- macaulay_6[i] /
    (1 + yield_6)
  
  # Calculate convexity
  convexity_6[i] <- sum(
    payment_times_6 *
      (payment_times_6 + 1) * pv_6
  ) / (price_6 * (1 + yield_6)^2)
}

# Calculate approximate price changes
approx_changes_6 <- -modified_6 * yield_changes_6 +
  0.5 * convexity_6 * yield_changes_6^2

# Calculate arithmetic average price change
mean_change_6 <- mean(approx_changes_6)

# Compare with quarterly returns from Exercise 5
differences_6 <- returns_5 - approx_changes_6

# Create results table
results_6 <- data.frame(
  Quarter = c("Q1", "Q2", "Q3", "Q4"),
  Yield_Change = yield_changes_6 * 100,
  Macaulay_Duration = macaulay_6,
  Modified_Duration = modified_6,
  Convexity = convexity_6,
  Approx_Change = approx_changes_6 * 100,
  Actual_Return = returns_5 * 100,
  Difference = differences_6 * 100
)

# Results
print(results_6)
print(mean_change_6)



## ---- exercise-7 ----
# Exercise 7

# Define maturities
maturities_7 <- 1:4

# Define annual coupon rates
coupons_7 <- c(0.015, 0.015, 0.0175, 0.01975)

# Define market prices
prices_7 <- c(1.01, 1.0075, 1.0025, 1.005)

# Construct cash flow matrix
CF_7 <- matrix(0, nrow = 4, ncol = 4)

for (i in 1:4) {
  
  CF_7[i, 1:i] <- coupons_7[i]
  
  CF_7[i, i] <- CF_7[i, i] + 1
}

# Calculate discount factors
df_7 <- as.numeric(
  solve(CF_7) %*% prices_7
)

# Calculate annual effective spot rates
spot_rates_7 <- df_7^(-1 / maturities_7) - 1

# Extract four-year spot rate
spot_rate_4y_7 <- spot_rates_7[4]

# Create results table
results_7 <- data.frame(
  Maturity = maturities_7,
  Coupon = coupons_7 * 100,
  Price = prices_7,
  Discount_Factor = df_7,
  Spot_Rate = spot_rates_7 * 100
)

# Results
print(CF_7)
print(results_7)
print(spot_rate_4y_7)


## ---- exercise-8 ----
# Exercise 8

# Use original monthly simple market returns
returns_8 <- data_3$Market_Return

# Define negative log-likelihood function
neg_loglik_8 <- function(params) {
  
  lambda <- params[1]
  omega <- params[2]
  alpha <- params[3]
  beta <- params[4]
  
  # Ensure valid GARCH parameters
  if (omega <= 0 || alpha < 0 || beta < 0 ||
      alpha + beta >= 1) {
    return(1e10)
  }
  
  n <- length(returns_8)
  
  h <- numeric(n)
  epsilon <- numeric(n)
  
  # Initialise conditional variance
  h[1] <- var(returns_8)
  
  epsilon[1] <- returns_8[1] - lambda * h[1]
  
  # Calculate conditional variances and residuals
  for (t in 2:n) {
    
    h[t] <- omega +
      alpha * epsilon[t - 1]^2 +
      beta * h[t - 1]
    
    epsilon[t] <- returns_8[t] - lambda * h[t]
  }
  
  # Calculate negative Gaussian log-likelihood
  -sum(
    dnorm(
      epsilon,
      mean = 0,
      sd = sqrt(h),
      log = TRUE
    )
  )
}

# Define initial parameter values
start_params_8 <- c(
  lambda = 1,
  omega = var(returns_8) * 0.1,
  alpha = 0.1,
  beta = 0.8
)

# Estimate model parameters
fit_8 <- optim(
  par = start_params_8,
  fn = neg_loglik_8,
  method = "L-BFGS-B",
  lower = c(-Inf, 1e-10, 0, 0),
  upper = c(Inf, Inf, 0.999, 0.999),
  control = list(
    maxit = 10000,
    parscale = c(1, var(returns_8), 0.1, 0.1)
  )
)

# Extract estimated lambda
lambda_8 <- unname(fit_8$par["lambda"])

# Create results table
results_8 <- data.frame(
  Parameter = names(fit_8$par),
  Estimate = as.numeric(fit_8$par)
)

# Results
print(results_8)
print(lambda_8)

# Check convergence
print(fit_8$convergence)