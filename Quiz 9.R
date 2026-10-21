## >>> GET & SAVE (details in the R guide) -------------------------
## GET, git mode  -> run in the Console:
##   download.file("https://raw.githubusercontent.com/isaaccloh/ECON377/main/377_2026/D15/D15_starter.R", "D15.R")
## GET, easy mode -> copy this file from github.com/isaaccloh/ECON377 (377_2026/D15) into a new script
## SAVE your work -> commit + push D15.R to your own econ377 repo (or upload it on github.com)
## ----------------------------------------------------------------

## ECN 377 - Day 15 STARTER  |  Assumptions, unbiasedness, omitted-variable bias
## ------------------------------------------------------------------
## An omitted variable biases OLS if it (1) affects Y AND (2) is correlated with X.
## Fill the comments, then upload to GitHub.
## ------------------------------------------------------------------

library(wooldridge)
data("meap93")

## ---- Demo: OVB in the wild ----
## What you're learning: a "wrong sign" often means a confounder, not a real effect.
lm(math10 ~ lnchprg, data = meap93)$coefficients   # 32.14 and -0.319 (negative!)
## The negative slope does NOT mean free lunch lowers scores -- poverty drives both.

## ================= PROBLEMS (your turn) =========================
## Model: wage = b0 + b1*educ + U, with ability hiding in U.
## (a) Does ability (1) affect wage? (2) correlate with educ?   ANSWER:
## (b) Is the educ slope biased up or down? (Table 3.2)          ANSWER:
## (c) Which assumption fails?                                   ANSWER:

## ================= DEMO: unbiasedness and omitted-variable bias =================
## What you're learning: the OLS estimates change from sample to sample. On AVERAGE they
## hit the true beta0 and beta1 (unbiased) -- unless an omitted variable hiding in U is
## correlated with X. Then the whole cloud of estimates shifts away from the truth (bias).
## Run it one section at a time.

set.seed(377)
beta0 <- 1          # TRUE intercept (we only know it because we made up the population)
beta1 <- 2          # TRUE slope
n <- 20             # sample size

## A function that draws ONE random sample from the population  y = beta0 + beta1*x + u.
## delta = 0: U is pure noise, so E[U | X] = 0.
## delta > 0: an omitted variable equal to delta*x hides in U, so E[U | X] is NOT 0.
draw_sample <- function(delta) {
  x <- runif(n, min = 0, max = 10)
  u <- delta * x + rnorm(n, mean = 0, sd = 3)
  y <- beta0 + beta1 * x + u
  data.frame(x = round(x, 2), y = round(y, 2))
}

## ---- 1. One random sample ----
s <- draw_sample(delta = 0)
s                   # the data: 20 (x, y) pairs
plot(s$x, s$y, xlab = "x", ylab = "y", main = "One random sample")

## ---- 2. Estimate b0 and b1 from this sample, and plot the pair ----
reg <- lm(y ~ x, data = s)
reg$coefficients    # close to 1 and 2, but not exact
plot(reg$coefficients[1], reg$coefficients[2], pch = 19,
     xlim = c(-6, 7), ylim = c(1, 3.5),
     xlab = "b0-hat (intercept)", ylab = "b1-hat (slope)", main = "One sample = one point")
points(beta0, beta1, col = "red", pch = 4, cex = 3, lwd = 3)   # red X = the truth

## ---- 3. Repeat 1000 times: a cloud of estimates ----
reps <- 1000
b0hat <- numeric(reps)
b1hat <- numeric(reps)
for (r in 1:reps) {
  s <- draw_sample(delta = 0)
  reg <- lm(y ~ x, data = s)
  b0hat[r] <- reg$coefficients[1]
  b1hat[r] <- reg$coefficients[2]
}
plot(b0hat, b1hat, col = "gray", xlim = c(-6, 7), ylim = c(1, 3.5),
     xlab = "b0-hat (intercept)", ylab = "b1-hat (slope)", main = "1000 samples")
points(beta0, beta1, col = "red", pch = 4, cex = 3, lwd = 3)                   # truth
points(mean(b0hat), mean(b1hat), col = "blue", pch = 19, cex = 2)              # average estimate
c(mean_b0hat = mean(b0hat), mean_b1hat = mean(b1hat))                         # ~ 1 and ~ 2: unbiased

## ---- 4. Inject an omitted variable into U and repeat ----
## Now U contains delta*x: something that raises y AND moves with x (think: ability and educ).
delta <- 0.5
b0bias <- numeric(reps)
b1bias <- numeric(reps)
for (r in 1:reps) {
  s <- draw_sample(delta = delta)
  reg <- lm(y ~ x, data = s)
  b0bias[r] <- reg$coefficients[1]
  b1bias[r] <- reg$coefficients[2]
}
points(b0bias, b1bias, col = "orange")                                         # new cloud
points(beta0, beta1, col = "red", pch = 4, cex = 3, lwd = 3)                   # truth (on top)
points(mean(b0bias), mean(b1bias), col = "darkorange3", pch = 19, cex = 2)     # new average
c(mean_b0hat = mean(b0bias), mean_b1hat = mean(b1bias))                       # slope ~ 2.5, not 2: biased UP by delta
## Try delta <- -0.5 (biased DOWN) or delta <- 1 and rerun section 4.

# 14 - find new OLS slope given b1, every value divided by 1000
beta1 <- 0.14
new_beta1 <- beta1 * 1000
new_beta1

# 17 - find what percent y changes when x rises by 1 given log(y)hat 
beta1 <- 0.02
pct_change <- 100 * beta1 * 1
pct_change

# 19 - by how many units does y change when x rises by 17% given yhat
beta1 <- 57.2
pct_x <- 17
deltay <- (beta1 / 100) * pct_x
deltay

# 1 - only b0 changes in a log-log regression log(salary)


# 5 - given log-log regression log(y) = 4.3 + 0.26log(x), what percent does y change when x falls by 18%?
0.26 * (-18)

# 6 - by about what percent does predicted salary change when return on equity rises by 5 points?
reg <- lm(log(salary) ~ roe, data = ceosal1)
beta1 <- coef(reg)[2]
100 * beta1 * 5

# 9 - in wage = b0 + b1 * educ + U, the worker's ability which raises wages and tends to be higher for people with more eduction, is most likely to contribute to OVB to the OLS slope on educ 

# 13 - more spread-out values of X (a larger SSTx) makes Var(b1) smaller, holding all else fixed 

# 14 - under SLR1-SLR5, find sd(b1) given error sd = 4, x = (4, 6, 8, 9, 10)
x <- c(4, 6, 8, 9, 10)
sigma <- 4
sstx <- sum((x - mean(x))^2)
sigma / sqrt(sstx)

# 15 - find the estimate of the error variance sigma^2 given n = 49, SSr = 164
n <- 49
SSR <- 164
s2 <- SSR / (n - 2)
s2

# 16 - find standard error se(b1) given n = 9, SSR = 346, SSTx = 7
sigma_hat <- sqrt(346 / (9-2))
se <- sigma_hat / sqrt(7)
se