# SIT718 Part B Q6: Boundary basis change analysis
# Identifies which currently-zero variable enters the basis at each boundary
# of the North revenue ranging.

library(lpSolveAPI)

solve_with_obj <- function(obj_coeffs) {
  lprec <- make.lp(0, 6)
  lp.control(lprec, sense = "max")
  set.objfn(lprec, obj_coeffs)
  add.constraint(lprec, c(1, 0, 1, 0, 1, 0), "<=", 30)
  add.constraint(lprec, c(0, 1, 0, 1, 0, 1), "<=", 25)
  add.constraint(lprec, c(2, 2, 5, 5, 1.5, 1.5), "<=", 130)
  add.constraint(lprec, c(4, 4, 3, 3, 2, 2), "<=", 180)
  add.constraint(lprec, c(1, 1, 0, 0, 0, 0), ">=", 8)
  add.constraint(lprec, c(0, 0, 1, 1, 0, 0), ">=", 5)
  add.constraint(lprec, c(0, 0, 0, 0, 1, 1), ">=", 5)
  add.constraint(lprec, c(0, 0, 1, 0, 0, 0), "<=", 18)
  set.bounds(lprec, lower = rep(0, 6))
  solve(lprec)
  list(z = get.objective(lprec), x = get.variables(lprec))
}

base_obj <- c(530, 450, 700, 550, 430, 380)
var_names <- c("xWN", "xWS", "xCN", "xCS", "xBN", "xBS")

report <- function(label, r) {
  cat(sprintf("\n%s\n", label))
  cat(sprintf("  Z* = $%.2f\n", r$z))
  for (i in 1:6)
    cat(sprintf("  %s = %.4f ha  %s\n", var_names[i], r$x[i],
                ifelse(r$x[i] > 1e-6, "(active)", "")))
}

cat("BASELINE\n")
r <- solve_with_obj(base_obj)
report("Current optimum (xWN profit=530, xCN profit=700):", r)

cat("\n========== WHEAT NORTH (xWN) BOUNDARIES ==========\n")
cat("Profit range from R sensitivity: [500, 600]\n")
cat("Revenue range (cost=150): [$650, $750]\n")

obj <- base_obj; obj[1] <- 499
report("Lower bound test: xWN profit = 499 (revenue $649, below $650):", solve_with_obj(obj))

obj <- base_obj; obj[1] <- 601
report("Upper bound test: xWN profit = 601 (revenue $751, above $750):", solve_with_obj(obj))

cat("\n========== CANOLA NORTH (xCN) BOUNDARIES ==========\n")
cat("Profit range from R sensitivity: [630, 950]\n")
cat("Revenue range (cost=300): [$930, $1250]\n")

obj <- base_obj; obj[3] <- 629
report("Lower bound test: xCN profit = 629 (revenue $929, below $930):", solve_with_obj(obj))

obj <- base_obj; obj[3] <- 951
report("Upper bound test: xCN profit = 951 (revenue $1251, above $1250):", solve_with_obj(obj))