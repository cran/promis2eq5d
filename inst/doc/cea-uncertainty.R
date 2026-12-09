## ----include = FALSE----------------------------------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>")
fmt <- function(x) formatC(x, format = "f", digits = 4)

## -----------------------------------------------------------------------------
library(promis2eq5d)

## -----------------------------------------------------------------------------
dim(p2e_example_trial)
head(p2e_example_trial[, c("id", "arm", "month", "age", "female")])
table(p2e_example_trial$arm, p2e_example_trial$month)

## -----------------------------------------------------------------------------
coh <- predict_eq5d(p2e_example_trial, country = "UK", mode = "cohort",
                    group = c("arm", "month"), draws = 200, seed = 1)
coh
summary(coh)

## -----------------------------------------------------------------------------
m <- as.matrix(coh)
dim(m)
rownames(m)

## -----------------------------------------------------------------------------
months <- c(0, 6, 12)
inc <- sapply(months, function(t) m[paste0("treatment, ", t), ] -
                                  m[paste0("control, ", t), ])
colnames(inc) <- paste("month", months)
round(t(apply(inc, 2, function(x) c(mean = mean(x), quantile(x, c(0.025, 0.975))))), 4)

## -----------------------------------------------------------------------------
qaly <- function(m, arm) {
  u <- function(month) m[paste0(arm, ", ", month), ]
  (u(0) + u(6)) / 2 * 0.5 + (u(6) + u(12)) / 2 * 0.5
}
d_qaly <- qaly(m, "treatment") - qaly(m, "control")
round(c(mean = mean(d_qaly), quantile(d_qaly, c(0.025, 0.975))), 4)

## -----------------------------------------------------------------------------
coh_ind <- predict_eq5d(p2e_example_trial, country = "UK", mode = "cohort",
                        group = c("arm", "month"), id = "id",
                        within_id = "independent", draws = 200, seed = 2)
coh_com <- predict_eq5d(p2e_example_trial, country = "UK", mode = "cohort",
                        group = c("arm", "month"), id = "id",
                        within_id = "common", draws = 200, seed = 3)
d_ind <- qaly(as.matrix(coh_ind), "treatment") - qaly(as.matrix(coh_ind), "control")
d_com <- qaly(as.matrix(coh_com), "treatment") - qaly(as.matrix(coh_com), "control")
round(rbind(
  independent = c(mean = mean(d_ind), sd = sd(d_ind), quantile(d_ind, c(0.025, 0.975))),
  common      = c(mean = mean(d_com), sd = sd(d_com), quantile(d_com, c(0.025, 0.975)))
), 4)

