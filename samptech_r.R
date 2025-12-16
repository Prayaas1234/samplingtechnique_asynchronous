# -----------------------------
# Sampling 2: Stratified Sampling
# Estimation of Population Mean
# -----------------------------

# INPUT DATA (Example values)
strata <- data.frame(
  Stratum = c("A", "B", "C"),
  Nh = c(400, 350, 250),      # Population in each stratum
  Sh = c(12, 18, 10),        # Standard deviation in each stratum
  Cost = c(5, 8, 4),         # Cost per observation
  Time = c(1.2, 1.5, 1.0)    # Time per observation
)

# Allowable sampling bias (error)
B <- 2

# Total population
N <- sum(strata$Nh)

# -----------------------------------
# 1. PROPORTIONAL ALLOCATION
# -----------------------------------
n_prop <- sum(strata$Nh * strata$Sh^2) / (N * B^2)

strata$n_proportional <- n_prop * (strata$Nh / N)

# -----------------------------------
# 2. NEYMAN ALLOCATION
# -----------------------------------
n_neyman <- (sum(strata$Nh * strata$Sh)^2) / (N^2 * B^2)

strata$n_neyman <- n_neyman * 
  (strata$Nh * strata$Sh) / sum(strata$Nh * strata$Sh)

# -----------------------------------
# 3. OPTIMISED ALLOCATION
# (Cost & Time Based)
# -----------------------------------
weight_opt <- strata$Nh * strata$Sh / sqrt(strata$Cost * strata$Time)

n_opt <- (sum(weight_opt)^2) / (N^2 * B^2)

strata$n_optimised <- n_opt * weight_opt / sum(weight_opt)

# -----------------------------------
# RESULTS
# -----------------------------------
print("Stratum-wise Sample Allocation:")
print(strata)

cat("\nTotal Sample Size (Proportional):", round(n_prop), "\n")
cat("Total Sample Size (Neyman):", round(n_neyman), "\n")
cat("Total Sample Size (Optimised):", round(n_opt), "\n")
