# SIT718 Assessment 3 | Part A: VicFarm Two-Crop LP
# Objective: Maximise Z = 500W + 650C
# Outputs:
#   partA_graph.png       Q3 constraint graph
#   partA_isoprofit.png   Iso-profit family proving F is optimal
#   partA_q7.png          Q7 sensitivity: iso-profit rotation
#   partA_q8.png          Q8 shadow price: optimum slides along Labour line
# Author: Tahsinul Haque Dhrubo

library(lpSolveAPI)

W <- seq(0, 26, length.out = 400)


# ===================================================================
# Q3: Constraint graph and feasible region
# ===================================================================
png("partA_graph.png", width = 1800, height = 1400, res = 200)
par(mar = c(5, 5, 4, 2), family = "sans")

plot(NA, xlim = c(0, 26), ylim = c(0, 22),
     xlab = "Wheat, W (hectares)", ylab = "Canola, C (hectares)",
     main = "VicFarm: Feasible region and optimal corner",
     cex.lab = 1.1, cex.main = 1.15)
grid(lty = "dotted", col = "grey80")

polygon(c(5, 18, 15, 5), c(4, 4, 8, 12),
        col = adjustcolor("#FFE699", alpha.f = 0.6), border = "black", lwd = 1.5)

lines(W, (70 - 2*W)/5, col = "#2E75B6", lwd = 2.5)
lines(W, (84 - 4*W)/3, col = "#C00000", lwd = 2.5)
abline(v = 5, col = "#548235", lwd = 2.5)
abline(h = 4, col = "#7030A0", lwd = 2.5)

lines(W, (12700 - 500*W)/650, col = "#FF6600", lwd = 1.5, lty = 3)

text(20.5, 6.5, "2W + 5C = 70", col = "#2E75B6", srt = -12, cex = 0.9)
text(9, 14, "4W + 3C = 84", col = "#C00000", srt = -32, cex = 0.9)
text(3.2, 18, "W = 5", col = "#548235", srt = 90, cex = 0.9)
text(22, 4.5, "C = 4", col = "#7030A0", cex = 0.9)

points(c(5, 18, 5), c(4, 4, 12), pch = 19, cex = 1.3)
points(15, 8, pch = 19, cex = 1.8, col = "#C00000")

text(5.6, 4.6, "A (5, 4)\nZ = $5,100", adj = 0, cex = 0.85)
text(18.6, 3.0, "E (18, 4)\nZ = $11,600", adj = 0, cex = 0.85)
text(5.6, 12.5, "B (5, 12)\nZ = $10,300", adj = 0, cex = 0.85)
text(15.6, 8.7, "F (15, 8)\nZ = $12,700", adj = 0, cex = 0.95,
     col = "#990000", font = 2)

legend("topright", bg = "white", cex = 0.85,
       legend = c("Labour: 2W + 5C = 70", "Water: 4W + 3C = 84",
                  "Wheat min: W = 5", "Canola min: C = 4",
                  "Feasible region", "Iso-profit: Z = 12,700"),
       col = c("#2E75B6", "#C00000", "#548235", "#7030A0", "#FFE699", "#FF6600"),
       lty = c(1, 1, 1, 1, NA, 3), lwd = c(2.5, 2.5, 2.5, 2.5, NA, 1.5),
       pch = c(NA, NA, NA, NA, 15, NA), pt.cex = 1.8)

dev.off()
cat("Saved partA_graph.png\n")


# ===================================================================
# Viva plot 1: Iso-profit family proving F is optimal
# ===================================================================
png("partA_isoprofit.png", width = 1800, height = 1400, res = 200)
par(mar = c(5, 5, 4, 2), family = "sans")

plot(NA, xlim = c(0, 26), ylim = c(0, 22),
     xlab = "Wheat, W (hectares)", ylab = "Canola, C (hectares)",
     main = "Iso-profit lines sliding through the feasible region",
     cex.lab = 1.1, cex.main = 1.15)
grid(lty = "dotted", col = "grey80")

polygon(c(5, 18, 15, 5), c(4, 4, 8, 12),
        col = adjustcolor("#FFE699", alpha.f = 0.5), border = "black", lwd = 1.5)

lines(W, (70 - 2*W)/5, col = "#2E75B6", lwd = 2)
lines(W, (84 - 4*W)/3, col = "#C00000", lwd = 2)
abline(v = 5, col = "#548235", lwd = 2)
abline(h = 4, col = "#7030A0", lwd = 2)

Z_levels <- c(5100, 8000, 10300, 11600, 12700, 14000)
Z_colors <- c("#F4B183", "#FFD966", "#A9D18E", "#9DC3E6", "#FF6600", "#A6A6A6")
Z_lwd    <- c(1.5, 1.5, 1.5, 1.5, 2.5, 1.5)
Z_lty    <- c(3, 3, 3, 3, 1, 3)
for (i in seq_along(Z_levels))
  lines(W, (Z_levels[i] - 500*W)/650,
        col = Z_colors[i], lwd = Z_lwd[i], lty = Z_lty[i])

text(25, (5100 - 500*25)/650 + 0.5, "Z = $5,100",  col = "#F4B183", cex = 0.8, adj = 1)
text(25, (8000 - 500*25)/650 + 0.5, "Z = $8,000",  col = "#B8860B", cex = 0.8, adj = 1)
text(25, (10300 - 500*25)/650 + 0.5, "Z = $10,300", col = "#548235", cex = 0.8, adj = 1)
text(25, (11600 - 500*25)/650 + 0.5, "Z = $11,600", col = "#2E75B6", cex = 0.8, adj = 1)
text(25, (12700 - 500*25)/650 + 0.5, "Z = $12,700 (OPTIMUM)",
     col = "#FF6600", cex = 0.85, adj = 1, font = 2)
text(25, (14000 - 500*25)/650 + 0.5, "Z = $14,000 (infeasible)",
     col = "#A6A6A6", cex = 0.8, adj = 1)

points(c(5, 18, 5), c(4, 4, 12), pch = 19, cex = 1.2)
points(15, 8, pch = 19, cex = 1.7, col = "#C00000")
text(15.6, 8.7, "F (15, 8)", col = "#990000", font = 2, cex = 0.9, adj = 0)

legend("topright", bg = "white", cex = 0.85,
       legend = c("Labour: 2W + 5C = 70", "Water: 4W + 3C = 84",
                  "Wheat min: W = 5", "Canola min: C = 4",
                  "Feasible region", "Iso-profit lines", "Optimum line"),
       col = c("#2E75B6", "#C00000", "#548235", "#7030A0", "#FFE699",
               "#999999", "#FF6600"),
       lty = c(1, 1, 1, 1, NA, 3, 1),
       lwd = c(2, 2, 2, 2, NA, 1.5, 2.5),
       pch = c(NA, NA, NA, NA, 15, NA, NA), pt.cex = 1.5)

dev.off()
cat("Saved partA_isoprofit.png\n")


# ===================================================================
# Viva plot 2: Q7 iso-profit slope rotation as wheat cost k varies
# ===================================================================
png("partA_q7.png", width = 1800, height = 1400, res = 200)
par(mar = c(5, 5, 4, 2), family = "sans")

plot(NA, xlim = c(0, 26), ylim = c(0, 22),
     xlab = "Wheat, W (hectares)", ylab = "Canola, C (hectares)",
     main = "Q7: Iso-profit slope rotation as wheat cost k varies",
     cex.lab = 1.1, cex.main = 1.15)
grid(lty = "dotted", col = "grey80")

polygon(c(5, 18, 15, 5), c(4, 4, 8, 12),
        col = adjustcolor("#FFE699", alpha.f = 0.5), border = "black", lwd = 1.5)

lines(W, (70 - 2*W)/5, col = "#2E75B6", lwd = 3)
lines(W, (84 - 4*W)/3, col = "#C00000", lwd = 3)
abline(v = 5, col = "#548235", lwd = 1.5, lty = 2)
abline(h = 4, col = "#7030A0", lwd = 1.5, lty = 2)

draw_iso <- function(k, col, lty = 1, lwd = 2) {
  profit_W <- 650 - k
  W_seq <- seq(0, 26, length.out = 200)
  C_seq <- 8 + (profit_W/650)*(15 - W_seq)
  lines(W_seq, C_seq, col = col, lwd = lwd, lty = lty)
}

draw_iso(390,     "#2E75B6", lty = 2, lwd = 2.5)
draw_iso(150,     "#FF6600", lty = 1, lwd = 3)
draw_iso(-216.67, "#C00000", lty = 2, lwd = 2.5)

points(15, 8, pch = 19, cex = 1.8, col = "black")
text(15.6, 8.7, "F (15, 8)", font = 2, cex = 0.9, adj = 0)

text(2, 18, "k = $390/ha\n(upper bound,\nmatches Labour slope -2/5)",
     col = "#2E75B6", cex = 0.8, adj = 0, font = 2)
text(2, 13, "k = $150/ha (current)\nslope = -500/650",
     col = "#FF6600", cex = 0.8, adj = 0, font = 2)
text(18, 18, "k = -$216.67/ha\n(lower bound,\nmatches Water slope -4/3)",
     col = "#C00000", cex = 0.8, adj = 0, font = 2)

legend("bottomright", bg = "white", cex = 0.85,
       legend = c("Labour (binding at F)", "Water (binding at F)",
                  "Iso-profit at k = $150 (current)",
                  "Iso-profit at k = $390 (upper)",
                  "Iso-profit at k = -$216.67 (lower)"),
       col = c("#2E75B6", "#C00000", "#FF6600", "#2E75B6", "#C00000"),
       lty = c(1, 1, 1, 2, 2), lwd = c(3, 3, 3, 2.5, 2.5))

dev.off()
cat("Saved partA_q7.png\n")


# ===================================================================
# Viva plot 3: Q8 shadow price - optimum slides along Labour line
# ===================================================================
png("partA_q8.png", width = 1800, height = 1400, res = 200)
par(mar = c(5, 5, 4, 2), family = "sans")

plot(NA, xlim = c(0, 28), ylim = c(0, 18),
     xlab = "Wheat, W (hectares)", ylab = "Canola, C (hectares)",
     main = "Q8: Water shadow price | optimum slides along Labour line",
     cex.lab = 1.1, cex.main = 1.15)
grid(lty = "dotted", col = "grey80")

polygon(c(5, 18, 15, 5), c(4, 4, 8, 12),
        col = adjustcolor("#FFE699", alpha.f = 0.35), border = "grey60",
        lwd = 1, lty = 3)

polygon(c(5, 19.75, 17.5, 5), c(4, 4, 7, 12),
        col = adjustcolor("#C6E0B4", alpha.f = 0.5), border = "darkgreen", lwd = 1.5)

lines(W, (70 - 2*W)/5, col = "#2E75B6", lwd = 3)
lines(W, (84 - 4*W)/3, col = "#C00000", lwd = 2, lty = 3)
lines(W, (91 - 4*W)/3, col = "#C00000", lwd = 3)
abline(v = 5, col = "#548235", lwd = 1.5, lty = 2)
abline(h = 4, col = "#7030A0", lwd = 1.5, lty = 2)

points(15, 8, pch = 19, cex = 1.5, col = "grey50")
points(17.5, 7, pch = 19, cex = 1.8, col = "#FF6600")
arrows(15, 8, 17.5, 7, length = 0.15, lwd = 2.5, col = "#FF6600")

text(14.4, 8.7, "F (15, 8)\nZ = $12,700",
     col = "grey40", cex = 0.85, adj = 1)
text(18.5, 7.8, "F' (17.5, 7)\nZ = $13,300\n(+$600)",
     col = "#990000", font = 2, cex = 0.85, adj = 0)

W_seq <- seq(0, 28, length.out = 200)
lines(W_seq, (13300 - 500*W_seq)/650, col = "#FF6600", lwd = 1.5, lty = 3)

legend("topright", bg = "white", cex = 0.85,
       legend = c("Labour: 2W + 5C = 70 (unchanged)",
                  "Water: 4W + 3C = 84 (original)",
                  "Water: 4W + 3C = 91 (after +7 ML)",
                  "Original feasible region",
                  "Expanded feasible region",
                  "Optimum movement"),
       col = c("#2E75B6", "#C00000", "#C00000",
               "#FFE699", "#C6E0B4", "#FF6600"),
       lty = c(1, 3, 1, NA, NA, 1), lwd = c(3, 2, 3, NA, NA, 2.5),
       pch = c(NA, NA, NA, 15, 15, NA), pt.cex = 1.5)

dev.off()
cat("Saved partA_q8.png\n")


# ===================================================================
# Q6: LP solution with lpSolveAPI
# ===================================================================
lprec <- make.lp(0, 2)
lp.control(lprec, sense = "max")
set.objfn(lprec, c(500, 650))
colnames(lprec) <- c("W", "C")

add.constraint(lprec, c(2, 5), "<=", 70)  # Labour
add.constraint(lprec, c(4, 3), "<=", 84)  # Water
add.constraint(lprec, c(1, 0), ">=",  5)  # Wheat minimum
add.constraint(lprec, c(0, 1), ">=",  4)  # Canola minimum

rownames(lprec) <- c("Labour", "Water", "Wheat_min", "Canola_min")
set.bounds(lprec, lower = c(0, 0))

print(lprec)
solve(lprec)

opt_value <- get.objective(lprec)
opt_vars  <- get.variables(lprec)
opt_cons  <- get.constraints(lprec)

cat("\nOPTIMAL SOLUTION\n")
cat(sprintf("W* = %.4f ha,  C* = %.4f ha\n", opt_vars[1], opt_vars[2]))
cat(sprintf("Z* = $%.2f\n", opt_value))

cat("\nCONSTRAINT VERIFICATION\n")
rhs   <- c(70, 84, 5, 4)
sense <- c("<=", "<=", ">=", ">=")
for (i in 1:4) {
  slack <- ifelse(sense[i] == "<=", rhs[i] - opt_cons[i], opt_cons[i] - rhs[i])
  cat(sprintf("  %-12s LHS = %.2f %s %.2f   slack = %.2f   [%s]\n",
              rownames(lprec)[i], opt_cons[i], sense[i], rhs[i], slack,
              ifelse(abs(slack) < 1e-6, "BINDING", "non-binding")))
}

cat("\nSENSITIVITY ANALYSIS\n")
sens_obj <- get.sensitivity.obj(lprec)
sens_rhs <- get.sensitivity.rhs(lprec)

cat("Objective coefficient ranging:\n")
for (i in 1:2)
  cat(sprintf("  %-2s   from = %.4f   current = %.2f   till = %.4f\n",
              colnames(lprec)[i], sens_obj$objfrom[i], c(500, 650)[i], sens_obj$objtill[i]))

cat("Shadow prices:\n")
for (i in 1:4)
  cat(sprintf("  %-12s  dual = %.4f   RHS range = [%.2f, %.2f]\n",
              rownames(lprec)[i], sens_rhs$duals[i],
              sens_rhs$dualsfrom[i], sens_rhs$dualstill[i]))

cat(sprintf("\nQ8: Additional profit from +7 ML = 7 x %.4f = $%.2f\n",
            sens_rhs$duals[2], 7 * sens_rhs$duals[2]))