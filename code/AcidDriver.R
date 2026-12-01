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
d18O_a = treat$Acid.d18O[match(d18O_m$Treatment.Number, treat$Treatment.Number)]

# Bundle for JAGS
d = list(d18O_ut = d18O_ut[, 3:4], d18O_m = d18O_m[, 3:4], d18O_a = d18O_a,
         nteeth = nrow(d18O_ut), nsamples = nrow(d18O_m), tooth = tooth)

# Parameters to save
p = c("d18O_t", "a_ex", "f_ex", "d18O_p")

# Run the JAGS analysis
post = jags(d, NULL, p, "code/AcidJAGS.R", n.iter = 5000,
            n.burnin = 1000)

View(post$BUGSoutput$summary)
traceplot(post)
dev.off()

# Making a few extra items to make plotting easier
unique_idx    <- !duplicated(treat$Rinse.d18O) # To only plot unique values for d18O on the legend (rinse)
legend_d18O <- sort(treat$Rinse.d18O[unique_idx]) 
legend_colors <- (1:7)[unique_idx]

# Doing the same as above but for the acid
unique_ida    <- !duplicated(treat$Acid.d18O)
legend_d18Oa <- sort(treat$Acid.d18O[unique_ida])
legend_shapes <- c(22, 21, 24)

library(dplyr)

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
plot(d18O_m$d18O, post$BUGSoutput$median$d18O_p, 
     # bg = d18O_m$Treatment.Number, 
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
title("Acid exchange model")
#title(expression("Modeled δ"^18 * "O Matches Measured δ"^18 * "O"))

# Getting R^2 of acid model
cor(d18O_m$d18O, post$BUGSoutput$median$d18O_p)^2

# ________________________________________

# Statistical tests on the data
# Organizing measured and predicted values into a neat data frame
coords <- data.frame(
  Measured_d18O = d18O_m$d18O,
  Predicted_d18O = post$BUGSoutput$median$d18O_p,
  Treatment = d18O_m$Treatment.Number)

# ANOVA for measured values of treatments 1-3
# These treatments have the same rinse, different acid treatments
# Testing to see if the differences in results between treatments are statistically significant
t1t2t3 <- subset(coords, Treatment %in% c(1, 2, 3))

anova_result <- aov(Measured_d18O ~ factor(Treatment), data = t1t2t3)
summary(anova_result)

# T-test for measured values of treatments 4+6
# Treatment 6 is actually a redo of treatment 4, so I expect the difference between the two is not significant, but am doing this test to be thorough
t4t6 <- subset(coords, Treatment %in% c(4, 6))

t.test(Measured_d18O ~ factor(Treatment), data = t4t6)

#Same plot as above, colored by tooth
result$ID <- as.factor(result$Tooth.ID)
colors <- setNames(rainbow(length(levels(result$ID))), 
                   levels(result$ID))

plot(d18O_m$d18O, post$BUGSoutput$median$d18O_p, pch = 21, 
     bg = colors[ID], xlab = "Measured d18O", ylab = "Predicted d18O")
abline(0, 1)
legend("bottomright", legend = unique(result$Tooth.ID), pch = 21, 
       pt.bg = 1:7, bty = "n", cex = 0.8, ncol = 2)

# Combining the above two (colors for treatment, shapes for tooth)
# This one didn't really work out, it's difficult to read and there doesn't seem to be enough shapes that play well with the fill colors to make it work.
shapes <- as.factor(d18O_m$Treatment.Number)
pch_values <- c(19, 20, 21, 22, 23, 24, 25)[as.numeric(shapes)]

plot(d18O_m$d18O, post$BUGSoutput$median$d18O_p, pch = pch_values, 
     bg = colors[ID], xlab = "Measured d18O", ylab = "Predicted d18O")
abline(0, 1)
legend("bottomright", legend = unique(result$Tooth.ID), pch = 21, 
       pt.bg = 1:7, cex = 0.8, ncol = 2, title = "Tooth ID", bty = "n")
legend("topleft", legend = treat$Rinse.d18O, pch = c(19, 20, 21, 22, 23, 24, 25),
       pt.bg = "gray",col = "black", cex = 0.8, 
       title = "Rinse d18O", bty = "n")

# Compare true with untreated
plot(d18O_ut$d18O, post$BUGSoutput$median$d18O_t, pch = 21, 
     bg = "white")
abline(0, 1)