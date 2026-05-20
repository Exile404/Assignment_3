# SIT718 Assessment 3 | Part B: VicFarm Multi-Crop Multi-Field LP
# Variables: xWN, xWS, xCN, xCS, xBN, xBS (hectares)
# Net profit/ha: 530, 450, 700, 550, 430, 380
# Outputs:
#   partB_parameters.csv             Q3 parameter table
#   partB_allocation.png             Stacked bars showing paddock allocation
#   partB_shadow_prices.png          Shadow prices ranked
#   partB_profit_vs_resources.png    Profit vs labour scatter
#   partB_sensitivity_xCN.png        Z* vs canola N revenue
# Author: Tahsinul Haque Dhrubo

library(lpSolveAPI)

# ===== Q3: Parameter table =====
param_table <- data.frame(
  Variable    = c("xWN", "xWS", "xCN", "xCS", "xBN", "xBS"),
  Crop        = c("Wheat", "Wheat", "Canola", "Canola", "Barley", "Barley"),
  Paddock     = c("North", "South", "North", "South", "North", "South"),
  Revenue     = c(680, 600, 1000, 850, 550, 500),
  Cost        = c(150, 150, 300, 300, 120, 120),
  NetProfit   = c(530, 450, 700, 550, 430, 380),
  Labour_per_ha = c(2, 2, 5, 5, 1.5, 1.5),
  Water_per_ha  = c(4, 4, 3, 3, 2, 2)
)
write.csv(param_table, "partB_parameters.csv", row.names = FALSE)
cat("Saved partB_parameters.csv\n\n")


# ===== Q4: Build and solve LP =====
n_vars <- 6
lprec <- make.lp(0, n_vars)
lp.control(lprec, sense = "max")
set.objfn(lprec, c(530, 450, 700, 550, 430, 380))
colnames(lprec) <- c("xWN", "xWS", "xCN", "xCS", "xBN", "xBS")

add.constraint(lprec, c(1, 0, 1, 0, 1, 0), "<=", 30)
add.constraint(lprec, c(0, 1, 0, 1, 0, 1), "<=", 25)
add.constraint(lprec, c(2, 2, 5, 5, 1.5, 1.5), "<=", 130)
add.constraint(lprec, c(4, 4, 3, 3, 2, 2), "<=", 180)
add.constraint(lprec, c(1, 1, 0, 0, 0, 0), ">=", 8)
add.constraint(lprec, c(0, 0, 1, 1, 0, 0), ">=", 5)
add.constraint(lprec, c(0, 0, 0, 0, 1, 1), ">=", 5)
add.constraint(lprec, c(0, 0, 1, 0, 0, 0), "<=", 18)

rownames(lprec) <- c("North_area", "South_area", "Labour", "Water",
                     "Wheat_min", "Canola_min", "Barley_min", "Canola_N_max")
set.bounds(lprec, lower = rep(0, n_vars))

print(lprec)
solve(lprec)

opt_value <- get.objective(lprec)
opt_vars  <- get.variables(lprec)
opt_cons  <- get.constraints(lprec)

cat("\nOPTIMAL SOLUTION\n")
for (i in 1:n_vars)
  cat(sprintf("  %-4s = %.4f ha\n", colnames(lprec)[i], opt_vars[i]))
cat(sprintf("\nZ* = $%.2f per season\n", opt_value))

cat("\nCONSTRAINT VERIFICATION\n")
rhs   <- c(30, 25, 130, 180, 8, 5, 5, 18)
sense <- c("<=", "<=", "<=", "<=", ">=", ">=", ">=", "<=")
for (i in 1:8) {
  slack <- ifelse(sense[i] == "<=", rhs[i] - opt_cons[i], opt_cons[i] - rhs[i])
  cat(sprintf("  %-13s LHS = %7.2f %s %6.2f   slack = %6.2f   [%s]\n",
              rownames(lprec)[i], opt_cons[i], sense[i], rhs[i], slack,
              ifelse(abs(slack) < 1e-6, "BINDING", "non-binding")))
}

cat("\nSENSITIVITY ANALYSIS\n")
sens_obj <- get.sensitivity.obj(lprec)
sens_rhs <- get.sensitivity.rhs(lprec)

current_obj <- c(530, 450, 700, 550, 430, 380)
cat("Objective coefficient (net profit) ranging:\n")
for (i in 1:n_vars)
  cat(sprintf("  %-4s  from = %.4f   current = %.2f   till = %.4f\n",
              colnames(lprec)[i], sens_obj$objfrom[i], current_obj[i], sens_obj$objtill[i]))

cat("\nShadow prices and RHS ranges:\n")
for (i in 1:8)
  cat(sprintf("  %-13s  dual = %8.4f   RHS range = [%.2f, %.2f]\n",
              rownames(lprec)[i], sens_rhs$duals[i],
              sens_rhs$dualsfrom[i], sens_rhs$dualstill[i]))


# ===================================================================
# Viva plot 1: Paddock allocation (stacked bars)
# ===================================================================
png("partB_allocation.png", width = 1800, height = 1300, res = 200)
par(mar = c(5, 5, 4, 8), family = "sans", xpd = TRUE)

# Build a 3x2 matrix: rows = crops, cols = paddocks
alloc <- matrix(c(
  opt_vars[1], opt_vars[2],   # Wheat (N, S)
  opt_vars[3], opt_vars[4],   # Canola (N, S)
  opt_vars[5], opt_vars[6]    # Barley (N, S)
), nrow = 3, byrow = TRUE)
rownames(alloc) <- c("Wheat", "Canola", "Barley")
colnames(alloc) <- c("North (30 ha)", "South (25 ha)")

crop_colors <- c("#F4B183", "#FFD966", "#A9D18E")

bp <- barplot(alloc, beside = FALSE, col = crop_colors,
              ylim = c(0, 35), border = "black", lwd = 1.2,
              ylab = "Hectares allocated", main = "Optimal paddock allocation by crop",
              cex.lab = 1.1, cex.main = 1.15, cex.names = 1.05)

# Annotate each segment with its hectare value
y_positions <- function(col_vals) {
  cumsum(col_vals) - col_vals/2
}
for (j in 1:2) {
  ys <- y_positions(alloc[, j])
  for (i in 1:3) {
    if (alloc[i, j] > 0.5)
      text(bp[j], ys[i], sprintf("%.2f ha", alloc[i, j]),
           cex = 0.9, font = 2)
  }
  text(bp[j], sum(alloc[, j]) + 1.5,
       sprintf("Total: %.0f ha", sum(alloc[, j])),
       cex = 0.95, font = 2, col = "#333333")
}

# Dashed lines showing paddock capacity
segments(bp[1] - 0.4, 30, bp[1] + 0.4, 30, lty = 2, col = "red", lwd = 2)
segments(bp[2] - 0.4, 25, bp[2] + 0.4, 25, lty = 2, col = "red", lwd = 2)

legend("topright", inset = c(-0.22, 0), bg = "white", cex = 0.95,
       legend = c("Wheat", "Canola", "Barley", "Paddock cap"),
       fill  = c(crop_colors, NA),
       border = c("black", "black", "black", NA),
       lty   = c(NA, NA, NA, 2),
       col   = c(NA, NA, NA, "red"), lwd = c(NA, NA, NA, 2))

dev.off()
cat("\nSaved partB_allocation.png\n")


# ===================================================================
# Viva plot 2: Shadow prices ranked (horizontal bars)
# ===================================================================
png("partB_shadow_prices.png", width = 1800, height = 1200, res = 200)
par(mar = c(5, 9, 4, 4), family = "sans")

duals <- sens_rhs$duals
constraint_labels <- c("North area (per ha)", "South area (per ha)",
                        "Labour (per person-day)", "Water (per ML)",
                        "Wheat minimum", "Canola minimum",
                        "Barley minimum", "Canola N cap")
ord <- order(duals, decreasing = FALSE)
duals_sorted  <- duals[ord]
labels_sorted <- constraint_labels[ord]

bar_colors <- ifelse(duals_sorted > 0, "#C00000", "#A6A6A6")

bp <- barplot(duals_sorted, horiz = TRUE, names.arg = labels_sorted,
              las = 1, col = bar_colors, border = "black",
              xlim = c(0, max(duals_sorted) * 1.18),
              xlab = "Shadow price ($ per unit increase)",
              main = "Shadow prices: marginal value of each resource",
              cex.lab = 1.1, cex.main = 1.15, cex.names = 0.95)

for (i in seq_along(duals_sorted)) {
  if (duals_sorted[i] > 0) {
    text(duals_sorted[i] + max(duals_sorted) * 0.02, bp[i],
         sprintf("$%.2f", duals_sorted[i]), adj = 0, cex = 0.95, font = 2)
  } else {
    text(max(duals_sorted) * 0.02, bp[i],
         "non-binding ($0)", adj = 0, cex = 0.85, col = "#666666", font = 3)
  }
}

dev.off()
cat("Saved partB_shadow_prices.png\n")


# ===================================================================
# Viva plot 3: Profit vs labour scatter
# ===================================================================
png("partB_profit_vs_resources.png", width = 1800, height = 1300, res = 200)
par(mar = c(5, 5, 4, 2), family = "sans")

labour_x <- param_table$Labour_per_ha
profit_y <- param_table$NetProfit
crop_short <- substr(param_table$Crop, 1, 1)
paddock_short <- substr(param_table$Paddock, 1, 1)
point_labels <- paste0("x", crop_short, paddock_short)
point_colors <- c("#F4B183", "#F4B183", "#FFD966", "#FFD966", "#A9D18E", "#A9D18E")
point_pch    <- c(19, 1, 19, 1, 19, 1)  # filled = North, open = South

# Bubble size proportional to optimal allocation
bubble_size <- pmax(opt_vars * 0.6, 1.5)

plot(labour_x, profit_y, pch = point_pch, col = point_colors,
     bg = point_colors, cex = bubble_size, lwd = 2,
     xlim = c(0.5, 6), ylim = c(350, 750),
     xlab = "Labour required (person-days / ha)",
     ylab = "Net profit ($ / ha)",
     main = "Why the LP picks what it picks: profit vs labour",
     cex.lab = 1.1, cex.main = 1.15)
grid(lty = "dotted", col = "grey80")

# Label each point
text_offsets <- list(c(0.0, 35), c(0.0, -35), c(0.25, 0), c(0.25, 0),
                     c(0.0, 35), c(0.0, -35))
for (i in 1:6) {
  text(labour_x[i] + text_offsets[[i]][1],
       profit_y[i] + text_offsets[[i]][2],
       sprintf("%s (%.2f ha)", point_labels[i], opt_vars[i]),
       cex = 0.95, font = 2)
}

# Diagonal lines showing "profit per labour-day" efficiency contours
abline(a = 0, b = 100, col = "grey70", lty = 3)
abline(a = 0, b = 200, col = "grey70", lty = 3)
abline(a = 0, b = 300, col = "grey70", lty = 3)
text(5.8, 100*5.8 + 8, "$100/day",  col = "grey50", cex = 0.75, srt = 14)
text(3.5, 200*3.5 + 8, "$200/day",  col = "grey50", cex = 0.75, srt = 25)
text(2.2, 300*2.2 + 8, "$300/day",  col = "grey50", cex = 0.75, srt = 35)

legend("bottomright", bg = "white", cex = 0.85,
       legend = c("Wheat", "Canola", "Barley",
                  "North paddock (filled)", "South paddock (open)",
                  "Bubble size: hectares allocated"),
       pch = c(15, 15, 15, 19, 1, NA),
       col = c("#F4B183", "#FFD966", "#A9D18E", "black", "black", NA),
       pt.cex = c(1.5, 1.5, 1.5, 1.4, 1.4, NA))

dev.off()
cat("Saved partB_profit_vs_resources.png\n")


# ===================================================================
# Viva plot 4: Sensitivity of Z* on canola N revenue
# ===================================================================
# Sweep xCN profit coefficient and re-solve the LP for each value
solve_with_obj <- function(obj_coeffs) {
  lp <- make.lp(0, 6)
  lp.control(lp, sense = "max")
  set.objfn(lp, obj_coeffs)
  add.constraint(lp, c(1, 0, 1, 0, 1, 0), "<=", 30)
  add.constraint(lp, c(0, 1, 0, 1, 0, 1), "<=", 25)
  add.constraint(lp, c(2, 2, 5, 5, 1.5, 1.5), "<=", 130)
  add.constraint(lp, c(4, 4, 3, 3, 2, 2), "<=", 180)
  add.constraint(lp, c(1, 1, 0, 0, 0, 0), ">=", 8)
  add.constraint(lp, c(0, 0, 1, 1, 0, 0), ">=", 5)
  add.constraint(lp, c(0, 0, 0, 0, 1, 1), ">=", 5)
  add.constraint(lp, c(0, 0, 1, 0, 0, 0), "<=", 18)
  set.bounds(lp, lower = rep(0, 6))
  solve(lp)
  list(z = get.objective(lp), x = get.variables(lp))
}

profit_range  <- seq(500, 1100, by = 5)  # xCN profit sweep
revenue_range <- profit_range + 300       # convert to revenue
Z_curve       <- numeric(length(profit_range))
basis_change  <- character(length(profit_range))

for (i in seq_along(profit_range)) {
  obj_i <- c(530, 450, profit_range[i], 550, 430, 380)
  result <- solve_with_obj(obj_i)
  Z_curve[i] <- result$z
  active <- which(result$x > 1e-6)
  basis_change[i] <- paste(colnames(lprec)[active], collapse = "+")
}

png("partB_sensitivity_xCN.png", width = 1800, height = 1300, res = 200)
par(mar = c(5, 5, 4, 2), family = "sans")

plot(revenue_range, Z_curve, type = "l", lwd = 3, col = "#C00000",
     xlab = "Canola North revenue ($/ha)",
     ylab = "Optimal seasonal profit Z* ($)",
     main = "Q6: How Z* responds to canola North revenue",
     cex.lab = 1.1, cex.main = 1.15)
grid(lty = "dotted", col = "grey80")

# Mark the sensitivity range bounds from the LP output
abline(v = 930,  col = "#888888", lty = 2, lwd = 1.5)
abline(v = 1250, col = "#888888", lty = 2, lwd = 1.5)
text(930,  max(Z_curve) * 0.55, "Lower bound\n$930/ha\n(xCS enters,\nxCN exits)",
     adj = 1.05, cex = 0.85, col = "#444444")
text(1250, max(Z_curve) * 0.55, "Upper bound\n$1,250/ha\n(xWS exits,\nwater non-binding)",
     adj = -0.05, cex = 0.85, col = "#444444")

# Current operating point
points(1000, 27642.31, pch = 19, cex = 1.8, col = "#2E75B6")
text(1010, 27642.31 - 800, "Current\n$1,000/ha\nZ* = $27,642",
     col = "#2E75B6", font = 2, cex = 0.85, adj = 0)

# Shade the stable basis region
rect(930, par("usr")[3], 1250, par("usr")[4],
     col = adjustcolor("#C6E0B4", alpha.f = 0.20), border = NA)
text(1090, max(Z_curve) * 0.30, "Stable basis region",
     col = "darkgreen", font = 3, cex = 0.85)

dev.off()
cat("Saved partB_sensitivity_xCN.png\n")

cat("\nAll Part B outputs generated.\n")