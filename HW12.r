####################
### ZOO800: HW12 ###
####################

# Author:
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


# WORK # 

# A # 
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


# Assign 
k <- (sum(bass_augdec_df$changed == 1)) # count of females that chnages sexes
n <- nrow(bass_augdec_df) # total number of F bass caught after July each year

a <- k + 1 # 10
b <- n - k + 1 # 21

x <- seq(0, 1, length = 100) # spread points across large range to make curve smoother

plot(x, dbeta(x, a, b),
     type = "l", lwd = "2",
     xlab = "Proportion Chnaged Sex",
     ylab = "Probability Density")


# B # 
bass_CI <- qbeta(c(0.025, 0.095), a, b)
bass_CI




### --- Objective 2 --- ###

# A. Does the length of a female influence its probability of sex change given that it was recaptured
# after the end of the spawning season? Give a p value to support your answer.
        # a. Relevant functions: glm()
      
bass_mod <- glm(changed ~ Length_at_capture, 
                data = bass_augdec_df,
                family = "binomial")

summary(bass_mod)
### Based on the data, the model did not find length of a female bass at recapture
# to be a significant predictor of the probability that female will change sexes (p = 0.1). 


# B. By how much is the log odds of sex change predicted to change for every millimeter increase in length?

# Log odds of female bass sex change increase by 0.04 with every [1] milliliter increase in bass length.

        
# C. Plot the relationship between the probability of sex change for these individuals and length.
# Overlay the model estimated relationship on the data. Label axes appropriately and provide a figure caption
        # a. Relevant functions: predict.glm(), ggplot2()
        