# SIT718 Assessment 3 | Part C: Zero-Sum Game Negotiation
# VicFarm (row, maximiser) vs GrainCo (column, minimiser)
# Payoff matrix entries are payoffs to VicFarm ($'000s)
# Author: Tahsinul Haque Dhrubo

library(lpSolveAPI)

# ===== Payoff matrix =====
A <- matrix(c(10, -5, -8, 18), nrow = 2, byrow = TRUE)
rownames(A) <- c("Early (E)", "Standard (S)")
colnames(A) <- c("Low (L)",   "Market (M)")

cat("PAYOFF MATRIX (VicFarm's payoff in $'000s)\n")
print(A)


# ===== Q1: Saddle point check =====
cat("\nSADDLE POINT ANALYSIS\n")
row_mins <- apply(A, 1, min)
col_maxs <- apply(A, 2, max)
cat(sprintf("  Row minima:  E = %d,  S = %d\n", row_mins[1], row_mins[2]))
cat(sprintf("  Col maxima:  L = %d,  M = %d\n", col_maxs[1], col_maxs[2]))
maximin <- max(row_mins)
minimax <- min(col_maxs)
cat(sprintf("  Maximin (lower value) = %d\n", maximin))
cat(sprintf("  Minimax (upper value) = %d\n", minimax))
if (maximin == minimax) {
  cat("  Saddle point EXISTS. Game value =", maximin, "\n")
} else {
  cat("  No saddle point. Mixed strategy required.\n")
}


# ===== Q2: Analytical mixed strategy =====
a <- A[1,1]; b <- A[1,2]; c <- A[2,1]; d <- A[2,2]
denom <- a - b - c + d

p_E <- (d - c) / denom
p_S <- 1 - p_E
q_L <- (d - b) / denom
q_M <- 1 - q_L
v   <- (a*d - b*c) / denom

cat("\nANALYTICAL MIXED STRATEGY\n")
cat(sprintf("  VicFarm:  p(E) = %.4f = 26/41,  p(S) = %.4f = 15/41\n", p_E, p_S))
cat(sprintf("  GrainCo:  q(L) = %.4f = 23/41,  q(M) = %.4f = 18/41\n", q_L, q_M))
cat(sprintf("  Game value v = %.4f = 140/41  ($%.0f per negotiation)\n", v, v*1000))


# ===== Q4: LP formulation =====
k <- abs(min(A)) + 1
A_shift <- A + k
cat(sprintf("\nLP FORMULATION (matrix shifted by k = %d)\n", k))
print(A_shift)

lp_vf <- make.lp(0, 2)
lp.control(lp_vf, sense = "min")
set.objfn(lp_vf, c(1, 1))
for (j in 1:2)
  add.constraint(lp_vf, A_shift[, j], ">=", 1)
colnames(lp_vf) <- c("y_E", "y_S")
rownames(lp_vf) <- c("col_L", "col_M")
set.bounds(lp_vf, lower = c(0, 0))

print(lp_vf)
solve(lp_vf)
y_sol      <- get.variables(lp_vf)
V_shift    <- 1 / sum(y_sol)
v_lp       <- V_shift - k
x_lp       <- y_sol * V_shift

cat("\nLP RESULT (VicFarm)\n")
cat(sprintf("  y_E = %.6f,  y_S = %.6f\n", y_sol[1], y_sol[2]))
cat(sprintf("  V_shift = %.4f,  v = V_shift - k = %.4f\n", V_shift, v_lp))
cat(sprintf("  Recovered strategy:  p(E) = %.4f,  p(S) = %.4f\n", x_lp[1], x_lp[2]))

lp_gc <- make.lp(0, 2)
lp.control(lp_gc, sense = "max")
set.objfn(lp_gc, c(1, 1))
for (i in 1:2)
  add.constraint(lp_gc, A_shift[i, ], "<=", 1)
colnames(lp_gc) <- c("z_L", "z_M")
rownames(lp_gc) <- c("row_E", "row_S")
set.bounds(lp_gc, lower = c(0, 0))
solve(lp_gc)
z_sol <- get.variables(lp_gc)
q_lp  <- z_sol / sum(z_sol)

cat("\nLP RESULT (GrainCo)\n")
cat(sprintf("  z_L = %.6f,  z_M = %.6f\n", z_sol[1], z_sol[2]))
cat(sprintf("  Recovered strategy:  q(L) = %.4f,  q(M) = %.4f\n", q_lp[1], q_lp[2]))


# ===== Q3: Sensitivity scan (fine resolution for exact boundary) =====
cat("\nSENSITIVITY ON a = payoff(E, L)\n")

check_saddle <- function(M) {
  rm <- apply(M, 1, min); cm <- apply(M, 2, max)
  max(rm) == min(cm)
}

# Fine scan to find exact boundary
a_range <- seq(-10, 30, by = 0.01)
results <- data.frame(a = a_range, saddle = NA, p_E = NA, q_L = NA, v = NA)
for (i in seq_along(a_range)) {
  a_i <- a_range[i]
  M_i <- matrix(c(a_i, -5, -8, 18), nrow = 2, byrow = TRUE)
  results$saddle[i] <- check_saddle(M_i)
  if (!results$saddle[i]) {
    denom_i <- a_i + 31
    results$p_E[i] <- 26 / denom_i
    results$q_L[i] <- 23 / denom_i
    results$v[i]   <- (a_i * 18 - 40) / denom_i
  }
}

mixed_rows <- results[!results$saddle, ]
cat(sprintf("  Mixed strategy valid for a > %.2f (exact boundary at a = -5)\n",
            min(mixed_rows$a)))
cat("  At a = -5, matrix gains a saddle point at (E, L), value = -5\n")
cat("  For a in (-5, infinity), mixed strategy basis is stable: both E and S\n")
cat("  played with positive probability, both L and M played with positive probability.\n")

cat("\n  Sample values:\n")
sample_a <- c(-6, -5, -4, 0, 5, 10, 15, 20, 25, 30)
for (a_i in sample_a) {
  M_i <- matrix(c(a_i, -5, -8, 18), nrow = 2, byrow = TRUE)
  if (check_saddle(M_i)) {
    cat(sprintf("    a = %3d:  SADDLE POINT (pure strategy)\n", a_i))
  } else {
    denom_i <- a_i + 31
    pE <- 26 / denom_i; qL <- 23 / denom_i
    vi <- (a_i*18 - 40) / denom_i
    cat(sprintf("    a = %3d:  p_E = %.4f,  q_L = %.4f,  v = %.4f\n", a_i, pE, qL, vi))
  }
}


# ===== Q3 plot =====
png("partC_sensitivity.png", width = 1800, height = 1300, res = 200)
par(mar = c(5, 5, 4, 5), family = "sans")

# Restrict to mixed regime for plotting probabilities
plot_data <- results[!is.na(results$v), ]

plot(plot_data$a, plot_data$v, type = "l", lwd = 2.5, col = "#C00000",
     xlim = c(-10, 30), ylim = c(-10, 20),
     xlab = "a = payoff for (Early Sale, Low Offer)",
     ylab = "Game value v ($'000s)",
     main = "Sensitivity of game value and mixed strategy on payoff a",
     cex.lab = 1.05, cex.main = 1.1)
grid(lty = "dotted", col = "grey80")

# Saddle region (a <= -5): value is constant at -5
abline(v = -5, col = "#888888", lty = 2, lwd = 1.5)
segments(-10, -5, -5, -5, col = "#C00000", lwd = 2.5, lty = 1)
text(-7.5, -7, "Saddle point\n(pure E, L)\nv = -5",
     col = "#444444", cex = 0.85)

# Current operating point
abline(v = 10, col = "#2E75B6", lty = 3, lwd = 1.5)
points(10, 140/41, pch = 19, cex = 1.6, col = "#2E75B6")
text(11.5, 4.5, "Current\na = 10\nv = 3.41", col = "#2E75B6", cex = 0.85, adj = 0)

# Boundary annotation
text(-4.5, 17, "a = -5\nboundary",
     col = "#444444", cex = 0.85, adj = 0)

# Add p_E and q_L on secondary axis
par(new = TRUE)
plot(plot_data$a, plot_data$p_E, type = "l", lwd = 2, col = "#2E75B6", lty = 1,
     xlim = c(-10, 30), ylim = c(0, 1), axes = FALSE, xlab = "", ylab = "")
lines(plot_data$a, plot_data$q_L, lwd = 2, col = "#548235", lty = 1)
axis(4, at = seq(0, 1, 0.2), col.axis = "#444444")
mtext("Probability  p(E) or q(L)", side = 4, line = 3, cex = 1.0, col = "#444444")

legend("topright", bg = "white", cex = 0.85,
       legend = c("v (game value, left axis)",
                  "p(E) (right axis)",
                  "q(L) (right axis)",
                  "Boundary a = -5",
                  "Current a = 10"),
       col = c("#C00000", "#2E75B6", "#548235", "#888888", "#2E75B6"),
       lty = c(1, 1, 1, 2, 3), lwd = c(2.5, 2, 2, 1.5, 1.5))

dev.off()
cat("\nSaved partC_sensitivity.png\n")


# ===== Asymptotic behaviour as a -> +infinity =====
cat("\nASYMPTOTIC LIMITS (a -> +infinity)\n")
cat("  p(E) = 26 / (a + 31)   -> 0+\n")
cat("  q(L) = 23 / (a + 31)   -> 0+\n")
cat("  v    = (18a - 40) / (a + 31)  -> 18\n")
cat("  Confirms upper bound on stability range is +infinity:\n")
cat("  both probabilities approach but never reach zero, so the\n")
cat("  basis is preserved for arbitrarily large a.\n")

# Numerical confirmation at large a
for (a_i in c(100, 1000, 100000)) {
  denom_i <- a_i + 31
  pE <- 26 / denom_i; qL <- 23 / denom_i; vi <- (a_i*18 - 40) / denom_i
  cat(sprintf("    a = %7d:  p_E = %.6f,  q_L = %.6f,  v = %.4f\n",
              a_i, pE, qL, vi))
}