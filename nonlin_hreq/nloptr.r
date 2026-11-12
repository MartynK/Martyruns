library(nloptr)

# Define the objective function to minimize
objective <- function(x) {
  r <- x[1]
  c <- x[2]
  c1 <- x[3]
  c2 <- x[4]
  c3 <- x[5]
  
  hrs <- run_multiple_simulations(
    data_all = data_all,
    r = r,
    c = c,
    c1 = c1,
    c2 = c2,
    c3 = c3
  )
  
  sum((hrs - data_all$hr)^2)
}

# Define the parameter bounds
lower_bounds <- c(0.01,0.1,30,60,60)  # Lower bound for 'c'
upper_bounds <- c(1,1,220,200,200)    # Upper bound for 'c'

# Define the optimization problem
problem <- nloptr(
  x0 = c(0.105,0.303,139,80,104),                # Initial guess for 'c'
  eval_f = objective,         # Objective function to minimize
  lb = lower_bounds,          # Lower bounds for the parameters
  ub = upper_bounds,          # Upper bounds for the parameters
  opts = list(
    algorithm = "NLOPT_GN_MLSL",  # Optimization algorithm (e.g., COBYLA)
    maxeval = 50,                   # Maximum number of function evaluations
    ftol_rel = 1e-6,                  # Relative function tolerance for convergence
    print_level = 3,
    local_opts = list(algorithm = "NLOPT_LN_BOBYQA")
  )
)



# Perform the optimization
result <- problem


# Extract the optimized parameter value
optimal_r <- result$solution[1]
optimal_c <- result$solution[2]
optimal_c1 <- result$solution[3]
optimal_c2 <- result$solution[4]
optimal_c3 <- result$solution[5]

# Print the optimization result
print(result)

# Plot the results
plot(data_all$Time, data_all$hr)
hrs <- run_multiple_simulations(
  data_all = data_all,
  r = optimal_r,
  c = optimal_c,
  c1 = optimal_c1,
  c2 = optimal_c2,
  c3 = optimal_c3
)
points(data_all$Time, hrs, col = "red")

cor( data_all$hr, hrs)
cor( data_all$hr, hrs)^2

