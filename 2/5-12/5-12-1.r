#Exercise 5.12.1 - Chapter 5 of the book "Pattern recognition" by Seyyedeh Fatemeh Pakzad
# Mean Vector: mu_i = 1 / sqrt(i)  =>  ||mu||^2 = sum(1 / i)

compute_trunk_known_mean <- function(l) {
  mu <- 1 / sqrt(seq_len(l))
  norm_mu_sq <- sum(mu^2)        # equal to sum(1/i)
  E_z <- norm_mu_sq              # E[z] = ||mu||^2
  var_z <- norm_mu_sq            # sigma_z^2 = ||mu||^2
  b_l <- sqrt(norm_mu_sq)        # equation(5.76)

# Eq. (5.75): integral from b_l to +Inf of the standard normal PDF  
  P_e <- integrate(
    function(z) dnorm(z),
    lower = b_l,
    upper = Inf
  )$value

  # Cross-check against 1 - pnorm(b_l) / pnorm(-b_l)
  P_e_check <- pnorm(-b_l)

  list(
    l = l,
    E_z = E_z,
    var_z = var_z,
    b_l = b_l,
    P_e_integral = P_e,
    P_e_pnorm = P_e_check
  )
}

# Summary table across multiple dimensions
dims <- c(1, 2, 5, 10, 20, 50, 100)
results_df <- do.call(
  rbind,
  lapply(dims, function(d) as.data.frame(compute_trunk_known_mean(d)))
)
print(results_df, digits = 6)

# --- 2. Monte Carlo simulation to verify E[z], Var(z), and P_e ---
set.seed(1405)
l <- 10
n_sim <- 100000
mu <- 1 / sqrt(seq_len(l))

# Generate half the samples from omega_1 and half from omega_2
half_n <- n_sim / 2
X_w1 <- matrix(rnorm(half_n * l), nrow = half_n, ncol = l) +
  matrix(mu, nrow = half_n, ncol = l, byrow = TRUE)
X_w2 <- matrix(rnorm(half_n * l), nrow = half_n, ncol = l) -
  matrix(mu, nrow = half_n, ncol = l, byrow = TRUE)

# Decision statistic: z = mu^T x
z_w1 <- as.vector(X_w1 %*% mu)
z_w2 <- as.vector(X_w2 %*% mu)

# Error in omega_1: z < 0  |  Error in omega_2: z > 0
err_w1 <- mean(z_w1 < 0)
err_w2 <- mean(z_w2 > 0)
P_e_sim <- 0.5 * err_w1 + 0.5 * err_w2


cat("\n--- Simulation vs. Theory (l =", l, ") ---\n")
cat("Simulated E[z | w1]:", mean(z_w1), " | Theoretical:", sum(mu^2), "\n")
cat("Simulated Var(z | w1):", var(z_w1), " | Theoretical:", sum(mu^2), "\n")
cat("Simulated P_e:", P_e_sim, " | Theoretical (Eq. 5.75):", pnorm(-sqrt(sum(mu^2))), "\n")

# --- 3. Plot error probability P_e as a function of feature dimension l ---
plot(
  results_df$l,
  results_df$P_e_integral,
  type = "b",
  pch = 19,
  xlab = "Number of features (l)",
  ylab = "Probability of error (P_e)",
  main = "Trunk's Example (Known Mean): P_e vs Dimension l"
)
grid()