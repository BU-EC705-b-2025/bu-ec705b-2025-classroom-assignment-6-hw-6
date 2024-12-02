check_match <- function(theta_true, theta_sol) {
  all(abs(theta_true - theta_sol) < .2 * theta_true)
}

# Test value function iteration
test_fp <- function() {
  X_states <- 0:3
  theta <- c(.2, 3)
  beta <- 0.95
  
  V <- get_V(X_states, theta, beta) 
  correct_V <- c(-4.248785, -4.564213, -4.691457, -4.760538)
  pass <- all(abs(V - correct_V) < 1e-3)
  
  cat("Passed value function iteration test:", pass) 
}

# Test full model with outer loop MLE and inner loop fixed point
test_full <- function() {
  beta = .95

  theta_true_1 = c(.2, 3)
  theta_true_2 = c(.1, 2.9)

  df_1 = read_csv("data/mechanic_data_1.csv", show_col_types = FALSE)
  df_2 = read_csv("data/mechanic_data_2.csv", show_col_types = FALSE)

  theta_sol_1 = get_theta_from_data(df_1, beta)
  theta_sol_2 = get_theta_from_data(df_2, beta)

  cat("First test:\n")
  cat("\tTrue theta_1: ", theta_true_1[1], "\n")
  cat("\tSolved theta_1: ", theta_sol_1[1], "\n")
  cat("\tTrue theta_2: ", theta_true_1[2], "\n")
  cat("\tSolved theta_2: ", theta_sol_1[2], "\n")

  pass_1 = check_match(theta_true_1, theta_sol_1)
  cat("\tTest 1 Passed: ", pass_1, "\n")

  cat("Second test\n")
  cat("\tTrue theta_1: ", theta_true_2[1], "\n")
  cat("\tSolved theta_1: ", theta_sol_2[1], "\n")
  cat("\tTrue theta_2: ", theta_true_2[2], "\n")
  cat("\tSolved theta_2: ", theta_sol_2[2], "\n")

  pass_2 = check_match(theta_true_2, theta_sol_2)
  cat("\tTest 2 passed: ", pass_2, "\n")
}

test_fp()
test_full()
