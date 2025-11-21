####################
### ZOO800: HW12 ###
####################

# Author: Rebekkah LaBlue
# Focus: GLMs
# Due: November 24, 2025


### SET UP ###

library(tidyverse)
library(dplyr)
library(purrr)
library(magrittr)
library(car)
library(units)
library(stats)
library(ggplot2)
library(viridis)
library(ggfortify)
library(here)
library(glmnet)
library(readxl)



###  --- Problem --- ###

### Black sea bass are a protogynous hermaphrodite – they change sex from female to male, although there
# are also primary males which first mature as males. They do not change from male to female and they
# change sex primarily after the end of the spawning season (May to July). The file BSB_tagging_data.xlsx
# contains the results of a tagging study conducted on this species. Individual black sea bass (BSB) were
# captured, tagged with a unique identifier, and released on the “Date_at_capture.” Some of these
# individuals were recaptured on the “Date_at_recapture.” Sex and length were recorded at both time
# points (though this file only includes the “Length_at_capture.” Sex change isn’t instantaneous, so some
# individuals recaptured while undergoing sex change are recorded as intersex. These individuals can also
# be thought of as having changed sex.
        
### Note: the data contains only those individuals which were recaptured. There may be irrelevant data in
# here and some observations with missing data that need to be deleted, but this is about as clean a data
# set as anyone will ever give you in real life.
      
### --- Objective 1 --- ###

# A. Plot a probability density function (probability density vs. proportions from 0 to 1) for the
# proportion of female black sea bass that changed sex out of all those which were recaptured
# after the end of the spawning season (i.e., after July).
        # a. Relevant functions: dbeta()
# B. Give the 95% CI for the probability of sex change for these individuals in A above.
        # a. Relevant functions: qbeta()



### A ###

# Load, examine data
bass_df <- read_xlsx("BSB_tagging_data.xlsx", col_names = TRUE)
sum(is.na(bass_df$Date_at_recapture)) # 4
sum(is.na(bass_df$Date_at_capture)) # 0
sum(is.na(bass_df$Sex_at_recapture)) # 0
sum(is.na(bass_df$Sex_at_capture)) # 0
sum(is.na(bass_df$Length_at_capture)) # 0

# Filter
bass_augdec_df <- bass_df %>%
  filter(!is.na(Date_at_recapture)) %>%
  mutate(
    Date_at_recapture = as.Date(Date_at_recapture), # assure correct date data formatting
    recapture_month = as.integer(format(Date_at_recapture, "%m")) # extract month # from date format for ease of filtering
  ) %>%
  filter(
    recapture_month > 7, # after July
    Sex_at_capture == "F" # female
  )

# Format for glm
bass_augdec_df <- bass_augdec_df %>%
  mutate(
    changed = ifelse(Sex_at_recapture != "F", 1, 0) # create binary response variable
  )
sum(bass_augdec_df$changed == 1) # 9

# Prepare variables
k <- (sum(bass_augdec_df$changed == 1)) # count of females that chnages sexes
n <- nrow(bass_augdec_df) # total number of F bass caught after July each year

a <- k + 1 # 10
b <- n - k + 1 # 21

x <- seq(0, 1, length = 100) # spread points across large range to make curve smoother

# Plot
plot(x, dbeta(x, a, b),
     type = "l", lwd = "2",
     xlab = "Proportion Changed Sex",
     ylab = "Probability Density")


### B ###

# Confidence interval
bass_CI <- qbeta(c(0.025, 0.095), a, b)
bass_CI




### --- Objective 2 --- ###

# A. Does the length of a female influence its probability of sex change given that it was recaptured
# after the end of the spawning season? Give a p value to support your answer.
        # a. Relevant functions: glm()
    
### A ###

# Construct model
bass_mod <- glm(changed ~ Length_at_capture, 
                data = bass_augdec_df,
                family = "binomial")

summary(bass_mod)
autoplot(bass_mod, which = 1:6) # not helpful for linearity, but useful for poutliers

### Based on the data, the model did not find the length of a female bass at recapture
# to be a significant predictor of the probability that female will change sexes (p = 0.1). 


# B. By how much is the log odds of sex change predicted to change for every millimeter increase in length?

### B ###
# Log odds of female bass sex change increase by 0.04 with every [1] milliliter increase in bass length.

        
# C. Plot the relationship between the probability of sex change for these individuals and length.
# Overlay the model estimated relationship on the data. Label axes appropriately and provide a figure caption
        # a. Relevant functions: predict.glm(), ggplot2()

# Create new range of evenly-spaced lengths to predict across and smooth probability curve
lengths_new <- seq(
  from = min(bass_augdec_df$Length_at_capture), # min - max [340 - 273 = 67]
  to = max(bass_augdec_df$Length_at_capture),
  length.out = 200
)

bass_new <- data.frame(Length_at_capture = lengths_new) # new data for predictions

# Prediction stats
bass_pred <- predict.glm(bass_mod, newdata = bass_new, type = "link", se.fit = TRUE) # run predictions, logit scale for meaningful fit, sefit (don't work for type = "response" ie. prob)

fit <- bass_pred$fit # fit on log odds scale
se <- bass_pred$se.fit # error
bass_new$prob <- plogis(bass_pred$fit) # convert to fit on prob scale for plot/interp ease

bass_new$prob_lwr <- plogis(fit - 1.96 * se) # 95% confidence interval
bass_new$prob_upr <- plogis(fit + 1.96 * se)

# Visualize
set.seed(333) # reproducible jitter
ggplot(bass_augdec_df, aes(x = Length_at_capture, y = changed)) +
  
  # Jitter points vertically because of nature of binary response
  geom_jitter( 
    width = 0,
    height = 0.05,
    alpha = 0.4
  ) +
  
  # Prediction line
  geom_line(
    data = bass_new,
    aes(x = Length_at_capture, y = prob),
    linewidth = 2,
    color = "orange"
  ) +
  
  # Confidence interval
  geom_ribbon(
    data = bass_new,
    aes(
      x = Length_at_capture,
      ymin = prob_lwr, 
      ymax = prob_upr),
    color = "gray",
    alpha = 0.05,
    inherit.aes = FALSE # do not adopt mappings from global aes
  ) +
  
  # Text elements
  labs(
    x = "Length at Capture (mm)",
    y = "Probability of Sex Change",
    caption = "Figure 1. Predicted probability of sex change in females of the protogynous hemaphroditic Black sea bass (Centropristis striata)
              in relation to body length (mm); previously tagged and measured, bass in this analysis were recaptured 
              between August and December (the end of the spawning season) of 2011 and 2012. The fitted logistic regression line (orange) 
              illustrates a slight increase in the probability of sex change with an increase in body length, however, 
              the effect was not statistically significant (p > 0.1) and a wide (95%) confidence interval (shaded) suggests 
              notable uncertainty around predicted probabilities."
  ) +
  
  # Visual elements
  theme_bw(base_size = 14) +
  theme(
    axis.title.x = element_text(margin = margin(t = 20)),
    axis.title.y = element_text(margin = margin(r = 20)),
    plot.caption = element_text(hjust = 0.5, margin = margin(t = 20))
  )