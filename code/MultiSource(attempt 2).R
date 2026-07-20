#Read in datasets
d18O_m_raw <- read.csv("data/BRT1-T7results.csv", stringsAsFactors = FALSE)
treated_idx <- which(d18O_m_raw$Treatment.Number  != 0) #which treatments are not equal to zero (i.e. all the actual treatments)
# Keep only the relevant columns
d18O_m <- as.matrix(d18O_m_raw[, c("d18O", "StDev")])
d18O_m_treated <- d18O_m[treated_idx, ]  # keep only treated rows

#I'm going to repeat everything above, but this time have a few more columns so that color-coding the plot can be done more easily
library(dplyr) #so I can use the 'arrange' function to make sure the data stays in the proper order
d18O_m_raw2 <- arrange(merge(d18O_m_raw, treat, by = "Treatment.Number", all.x = TRUE), Tooth.ID)
treated_idx2 <- which(d18O_m_raw2$Treatment.Number  != 0)
d18O_m2 <- as.matrix(d18O_m_raw2[, c("d18O", "StDev", "Acid.d18O", "Rinse.d18O")])
d18O_m_treated2 <- d18O_m2[treated_idx2, ]  # keep only treated rows
# Reordering it so the observed d18O is in the same order as above for the plot
d18O_m_treated3 <- d18O_m_treated2[match(d18O_m_treated[, 1], d18O_m_treated2[, 1]), ]

d18O_ut_raw = result[result$Treatment.Number == 0, ]
# d18O_ut_raw <- as.matrix(data.frame(lapply(d18O_ut, as.numeric))) This was in here but I don't think it neccesary
d18O_ut <- as.matrix(d18O_ut_raw[, c("d18O", "StDev")]) # Keep only the relevant columns

tooth <- match(d18O_m$Tooth.ID, d18O_ut$Tooth.ID) #telling which position of the first match between the first argument and second. (which position in d18O_m shows the untreated values for each tooth)

#Bundle for JAGS
data_list <- list(
  # nsamples = nrow(d18O_m), # This is what we put in originally. It has a length of 80 (all treatments+untreated samps). However, it's length differs from the d18O_m value in this list, which only includes the treated values, which may be causing an error.
  nsamples = nrow(d18O_m_treated), # Now it has the same length as the d18O_m that we have in this list
  nteeth = length(unique(tooth)), #10 total teeth
  tooth = tooth,            #  a vector that tells which indicies in 'd18O_m' contain the untreated data for each tooth
  d18O_m = d18O_m_treated,          # just the d18O and SD for all the treatments
  d18O_a = d18O_a,          # vector with acid composition for each sample (length of 70, list the composition of the treatment acid in chronological order)
  d18O_w = d18O_w,          # same as above but for the water composition
  d18O_ut = d18O_ut         # d18O and StDev of all untreated teeth
)

inits <- function() { # inits = initial values
  list(
    f = c(0.8, 0.1, 0.1),         # a reasonable starting mixture 0.8 0.1 0.1
    a_ex_acid = 1.03, # fractionation factor between acid and tooth (estimate, 1.02)
    a_ex_water = 1.03, # fractionation factor between water and tooth (estimate)
    d18O_t = rnorm(data_list$nteeth, 0, 1)  # random inits for each tooth
  )
}

parameters <- c("f", "a_ex_acid", "a_ex_water", "d18O_t", "d18O_p")

library(rjags)

jags_model <- jags.model(textConnection(jags_code), data = data_list, inits = inits, n.chains = 3)
update(jags_model, 2000) # updates and re-fits the model, burn-in of length 2000.

samps <- coda.samples(jags_model, variable.names = parameters, n.iter = 10000) # To run model for 10,000 iterations after burn-in

df <- as.data.frame(as.matrix(samps))

# Compute posterior mean predicted value for each sample
d18O_p_means <- colMeans(df[, grep("^d18O_p", names(df))]) # "^" means "starts with", so the 'grep' function is looking for names in the dataframe that start with "d18O_p"
# The df makes a dataframe of just the predicted values, and then the mean of each column is taken.
# Ultimately, this allows d18O_p_means to have 70 values that correspond with our 70 measured values

# Plot measured vs predicted
#plot(d18O_m_treated[,1], d18O_p_means,
 #    xlab = "Observed δ18O", ylab = "Predicted δ18O",
 #    main = "Model fit: observed vs. predicted")

# Trying to make a plot that I can color code
my_shapes <- c(17, 19, 18, 8)
my_groups <- sort(unique(d18O_m_treated3[, 4]))
my_colors <- c(2, 3, 4)
my_groupsC <- sort(unique(d18O_m_treated3[, 3]))
plot(d18O_m_treated3[,1], d18O_p_means,
     xlab = "Observed δ18O", ylab = "Predicted δ18O",
     main = "Model fit: observed vs. predicted",
     col = my_colors[factor(d18O_m_treated3[, 3], levels = my_groupsC)],
     pch = my_shapes[factor(d18O_m_treated3[, 4], levels = my_groups)])
legend("bottomright",
       title = "Acid δ18O",
       legend = my_groupsC,
       col = my_colors,
       pch = 19)
legend("topleft", 
       title = "Rinse δ18O",
       legend = my_groups,
       pch = my_shapes,
       col = "black")
abline(0, 1, col = "red", lty = 2)