library(R2jags)

# Read in datasets
treat = read.csv("data/BRT1-T7_treatments.csv")
result = read.csv("data/BRT1-T7results.csv")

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
     xlab = "")
lines(f.dens[[2]], lwd = 2, col = "brown")

# Compare predicted with measured
par(mar = c(8, 5, 2, 5)) # Plot margins, default is c(5.1, 4.1, 4.1, 2.1), c(bottom, left, top, right)
par(mgp = c(2, 0.7, 0))  # Axis label positions, default is c(3, 1, 0), c(label distance, number distance, tick marks)
plot(d18O_m$d18O, post.full$BUGSoutput$median$d18O_p, pch = 21, 
     bg = d18O_m$Treatment.Number, 
     xlab = expression("Measured δ"^18 * "O"), 
     ylab = expression("Predicted δ"^18 *"O"))
abline(0, 1)
legend("bottom",
       legend = treat$Rinse.d18O, 
       pch = 21, 
       pt.bg = 1:7, 
       bty = "y", 
       xpd = TRUE,
       title = expression("Rinse δ"^18 * "O (‰)"),
       inset = c(0, -0.35),
       ncol = 7,
       cex = 0.8)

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
