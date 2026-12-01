library(R2jags)

# Read in datasets
treat = read.csv("https://raw.githubusercontent.com/SPATIAL-Lab/OHexchange/refs/heads/main/data/BRT1-T7_treatments.csv")
result = read.csv("https://raw.githubusercontent.com/SPATIAL-Lab/OHexchange/refs/heads/main/data/BRT1-T7results.csv")

# Untreated (aka true) enamel d18O
d18O_ut = result[result$Treatment.Number == 0, ]

# Measured enamel d18O
d18O_m = result[result$Treatment.Number != 0, ]

# Tooth index linking d18O_m to d18O_ut
tooth = match(d18O_m$Tooth.ID, d18O_ut$Tooth.ID) #telling which position of the first match between the first argument and second. (which position in d18O_m shows the untreated values for each tooth)

# Treatment water d18O
d18O_w = treat$Rinse.d18O[match(d18O_m$Treatment.Number, treat$Treatment.Number)]
d18O_a = treat$Acid.d18O[match(d18O_m$Treatment.Number, treat$Treatment.Number)]

# Bundle for JAGS
d = list(d18O_ut = d18O_ut[, 3:4], d18O_m = d18O_m[, 3:4], d18O_w = d18O_w,
         d18O_a = d18O_a,
         nteeth = nrow(d18O_ut), nsamples = nrow(d18O_m), tooth = tooth)

# Parameters to save
p = c("d18O_t", "a_ex_acid", "a_ex_water", "f", "d18O_p")

# Run the JAGS analysis
post.full = jags(d, NULL, p, "code/MultisourceJAGS.R", n.iter = 6e4,
            n.burnin = 1e4, n.thin = 10)

# Check results
View(post.full$BUGSoutput$summary)
traceplot(post.full)
dev.off()

# Plot the mixing fractions
f.dens = apply(post.full$BUGSoutput$sims.list$f, 2, density)
plot(f.dens[[3]], xlim = c(0, 0.011), lwd = 2, col = "blue", main = "",
     xlab = "Mixing fraction")
lines(f.dens[[2]], lwd = 2, col = "brown")
legend("topleft",
       legend = c("Acid", "Rinse"),
       col = c("brown", "blue"),
       lwd = 2,
       inset = c(0.15, 0.05))

# Making a few extra items to make plotting easier
unique_idx    <- !duplicated(treat$Rinse.d18O) # To only plot unique values for d18O on the legend (rinse)
legend_d18O <- sort(treat$Rinse.d18O[unique_idx]) 
legend_colors <- (1:7)[unique_idx]

# Doing the same as above but for the acid
library(dplyr)
unique_ida    <- !duplicated(treat$Acid.d18O)
legend_d18Oa <- sort(treat$Acid.d18O[unique_ida])
legend_shapes <- c(22, 21, 24)

d18O_m2 <- d18O_m # For coloring points on graph properly
d18O_m2 <- d18O_m2 %>%
  mutate(new_col = case_when(
    Treatment.Number %in% c(1, 2, 3) ~ 4,
    Treatment.Number %in% c(4, 6) ~ 1,
    Treatment.Number %in% c(7) ~ 5,
    Treatment.Number %in% c(5) ~ 7,
    
    .default = NA
  ))

d18O_m2 <- d18O_m2 %>% # Same as above but for the acid
  mutate(new_col2 = case_when(
    Treatment.Number %in% c(1) ~ 22,
    Treatment.Number %in% c(2, 4, 5, 6, 7) ~ 21,
    Treatment.Number %in% c(3) ~ 24,
    
    .default = NA
  ))

# Compare predicted with measured
par(mar = c(8, 5, 2, 5)) # Plot margins, default is c(5.1, 4.1, 4.1, 2.1), c(bottom, left, top, right)
par(mgp = c(2, 0.7, 0), family = "serif")  # Axis label positions, default is c(3, 1, 0), c(label distance, number distance, tick marks)
plot(d18O_m$d18O, post.full$BUGSoutput$median$d18O_p, 
     bg = d18O_m2$new_col,
     pch = d18O_m2$new_col2, 
     xlab = expression("Measured δ"^18 * "O"), 
     ylab = expression("Predicted δ"^18 *"O"))
abline(0, 1)
legend("bottomright",
       legend = legend_d18O,
       pch = 21,
       pt.bg = legend_colors,
       bty = "y",
       xpd = NA,
       title = expression("Rinse δ"^18 * "O (‰)"),
       inset = c(0.03, 0.03),
       ncol = 1,
       cex = 0.8)
legend("bottomright",
       legend = legend_d18Oa,
       pch = legend_shapes,
       bty = "y",
       xpd = NA,
       title = expression("Acid δ"^18 * "O (‰)"),
       inset = c(0.29, 0.03),
       ncol = 1,
       cex = 0.8)
title("Multi-source model")

# Calculating r^2 for the measured vs modeled results
cor(d18O_m$d18O, post.full$BUGSoutput$median$d18O_p)^2

# Making a more zoomed-in plot so that the differences can be more easily seen with the single-source model
plot(d18O_m$d18O, post.full$BUGSoutput$median$d18O_p, 
     bg = d18O_m2$new_col,
     pch = d18O_m2$new_col2, 
     xlab = expression("Measured δ"^18 * "O"), 
     ylab = expression("Predicted δ"^18 *"O"),
xlim = c(-5, -3),
ylim = c(-5, -3))
abline(0, 1)

# Run the version with only rinse water

# Bundle for JAGS
d = list(d18O_ut = d18O_ut[, 3:4], d18O_m = d18O_m[, 3:4], d18O_w = d18O_w,
         nteeth = nrow(d18O_ut), nsamples = nrow(d18O_m), tooth = tooth)

# Parameters to save
p = c("d18O_t", "a_ex", "f_ex", "d18O_p")

# Run the JAGS analysis
post.ms = jags(d, NULL, p, "code/multisampleJAGS.R", n.iter = 5000,
            n.burnin = 1000)

# Compare
mod.full = lm(d18O_m$d18O ~ post.full$BUGSoutput$median$d18O_p)
mod.ms = lm(d18O_m$d18O ~ post.ms$BUGSoutput$median$d18O_p)

# No difference in the residual variance
var.test(mod.full$residuals, mod.ms$residuals)
