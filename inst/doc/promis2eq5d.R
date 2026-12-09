## ----include = FALSE----------------------------------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>")

## -----------------------------------------------------------------------------
library(promis2eq5d)

## -----------------------------------------------------------------------------
baseline <- subset(p2e_example_trial, month == 0)
dim(baseline)
names(baseline)

## -----------------------------------------------------------------------------
p2e_columns()

## -----------------------------------------------------------------------------
uk <- predict_eq5d(baseline, country = "UK", interval = TRUE, dimensions = TRUE)
uk
summary(uk)

## -----------------------------------------------------------------------------
ind <- predict_eq5d(baseline, country = "UK", mode = "individual",
                    draws = 200, seed = 1)
ind
head(summary(ind))
dim(as.matrix(ind))

## -----------------------------------------------------------------------------
coh <- predict_eq5d(baseline, country = "UK", mode = "cohort", group = "arm",
                    draws = 200, seed = 2)
coh
summary(coh)

## -----------------------------------------------------------------------------
m <- as.matrix(coh)
delta <- m["treatment", ] - m["control", ]
quantile(delta, c(0.025, 0.5, 0.975))

## -----------------------------------------------------------------------------
us <- predict_eq5d(baseline, country = "USA")
us

## -----------------------------------------------------------------------------
us_direct <- predict_eq5d(baseline, country = "USA", family = "direct")
us_direct

## ----eval = FALSE-------------------------------------------------------------
# # S1 suits item-only data such as the example trial; S3 is the set for
# # data with T-scores
# p2e_download("R09_chain", "S1")
# predict_eq5d(my_data, country = "UK", method = "R09_chain")

