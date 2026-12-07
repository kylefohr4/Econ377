# ==============================================================================
# ECN 377 -- Final exam study script
# Organized to match the study guide sections (1-10).
# Each section has reusable code: swap in new numbers/variables and rerun.
# Tip: keep unrounded values in R; round() only at the very last step.
# ==============================================================================

# install.packages("wooldridge")   # run once if needed
library(wooldridge)
data(wage1); data(meap93); data(gpa1); data(campus); data(hprice2)


# ==============================================================================
# 1. FOUNDATIONS AND SIMPLE REGRESSION (Days 1-12)
# ==============================================================================

# ---- Expected value and variance from a probability table --------------------
x <- c(0, 1, 2, 3)            # values of X  (EDIT)
p <- c(0.1, 0.3, 0.4, 0.2)    # probabilities (EDIT; must sum to 1)
sum(p)                        # check = 1
EX   <- sum(x * p)            # E(X)
VarX <- sum((x - EX)^2 * p)   # Var(X) = E[(X - E(X))^2]
sdX  <- sqrt(VarX)
c(EX = EX, VarX = VarX, sdX = sdX)

# ---- Sample mean, variance, sd -----------------------------------------------
mean(wage1$wage)
var(wage1$wage)               # divides by n - 1
sd(wage1$wage)
nrow(wage1)

# Mean within a group
mean(wage1$wage[wage1$female == 1])   # women
mean(wage1$wage[wage1$female == 0])   # men
mean(wage1$wage[wage1$educ >= 16])    # any condition works

# ---- Simple regression "by hand" vs lm() --------------------------------------
y <- wage1$wage; xx <- wage1$educ
b1 <- sum((xx - mean(xx)) * (y - mean(y))) / sum((xx - mean(xx))^2)  # slope
b0 <- mean(y) - b1 * mean(xx)                                       # intercept
c(b0 = b0, b1 = b1)

reg <- lm(wage ~ educ, data = wage1)
reg$coefficients              # should match b0, b1
reg$coefficients[2]           # slope only

yhat <- reg$fitted.values     # fitted values
uhat <- reg$residuals         # residuals
SST <- sum((y - mean(y))^2)
SSE <- sum((yhat - mean(y))^2)
SSR <- sum(uhat^2)
c(SST = SST, SSE = SSE, SSR = SSR)
1 - SSR / SST                 # R^2 by hand
summary(reg)$r.squared        # R^2 from R

# Predicted value and predicted change
predict(reg, newdata = data.frame(educ = 12))        # y-hat at educ = 12
reg$coefficients[2] * 4                              # change in y-hat if educ rises by 4


# ==============================================================================
# 2. FUNCTIONAL FORM AND MULTIPLE REGRESSION (Days 13-19)
# ==============================================================================

# ---- Rescaling ----------------------------------------------------------------
# Y*c -> all coefficients multiplied by c. X*c -> that slope divided by c.
reg_a <- lm(wage ~ educ, data = wage1)
reg_b <- lm(I(wage * 100) ~ educ, data = wage1)      # Y in cents: coefs x100
reg_c <- lm(wage ~ I(educ * 12), data = wage1)       # X in months: slope / 12
rbind(reg_a$coefficients, reg_b$coefficients, reg_c$coefficients)

# ---- Log-level: log(y) = b0 + b1*x  ->  %change in y = 100 * b1 * change in x ---
reg_ll <- lm(log(wage) ~ educ, data = wage1)
100 * reg_ll$coefficients[2]                         # approx % change per extra year
# Predicted log(y) -> y: use exp()
exp(predict(reg_ll, newdata = data.frame(educ = 12)))

# ---- Log-log: slope is an elasticity -------------------------------------------
reg_el <- lm(log(price) ~ log(nox), data = hprice2)
reg_el$coefficients[2]       # 1% increase in nox -> this % change in price

# ---- Unbiasedness / Var(b1) in simple regression -------------------------------
# Var(b1) = sigma^2 / SSTx,  SSTx = (n-1) * S_x^2.
# A sample k times as large -> Var divided by k -> sd divided by sqrt(k).
sigma2_hat <- sum(reg$residuals^2) / reg$df.residual
SSTx <- sum((wage1$educ - mean(wage1$educ))^2)
all.equal(SSTx, (nrow(wage1) - 1) * var(wage1$educ))  # TRUE
sqrt(sigma2_hat / SSTx)                               # se(b1)
summary(reg)$coefficients[2, 2]                       # matches

k <- 4
sqrt(sigma2_hat / (k * SSTx))                         # sd with sample k times larger
sqrt(sigma2_hat / SSTx) / sqrt(k)                     # same thing

# Simulation: across many samples, b1-hat averages out to beta1
set.seed(377)
beta0 <- 1; beta1 <- 2; n <- 50; reps <- 5000
b1_draws <- replicate(reps, {
  xs <- rnorm(n, 10, 3)
  ys <- beta0 + beta1 * xs + rnorm(n, 0, 4)
  coef(lm(ys ~ xs))[2]
})
mean(b1_draws)    # close to 2 (unbiased)
sd(b1_draws)      # sampling sd of b1-hat
hist(b1_draws, breaks = 40, main = "Sampling distribution of b1-hat",
     xlab = "b1-hat"); abline(v = beta1, col = "red", lwd = 2)

# ---- Multiple regression: ceteris paribus slopes, prediction -------------------
mreg <- lm(wage ~ educ + exper + tenure, data = wage1)
summary(mreg)
coef(mreg)

# Prediction with several variables
predict(mreg, newdata = data.frame(educ = 12, exper = 5, tenure = 2))
# Predicted change: use only the slopes of the variables that change
coef(mreg)["educ"] * 2 + coef(mreg)["exper"] * 1     # educ +2, exper +1

# ---- OLS properties --------------------------------------------------------------
# Line passes through the point of means
xbar <- colMeans(wage1[, c("educ", "exper", "tenure")])
sum(coef(mreg) * c(1, xbar))      # equals...
mean(wage1$wage)                  # ...mean of y
# Residuals average to zero and are uncorrelated with each regressor
mean(mreg$residuals)                               # ~ 0
cor(mreg$residuals, wage1$educ)                    # ~ 0
cor(mreg$residuals, wage1$exper)                   # ~ 0
cor(mreg$residuals, wage1$tenure)                  # ~ 0

# ---- MLR3 (no perfect collinearity) failing ---------------------------------------
wage1$educ2 <- 2 * wage1$educ                      # perfect linear function of educ
lm(wage ~ educ + educ2, data = wage1)              # R returns NA for educ2
# MLR4 (zero conditional mean) fails when an omitted factor is correlated with X
# -> see omitted-variable bias below.


# ==============================================================================
# 3. OMITTED-VARIABLE BIAS (Days 19-20)
# ==============================================================================
# True model: y = b0 + b1*x1 + b2*x2 + u.  Short regression omits x2.
# b1-tilde = b1-hat + b2-hat * delta1-tilde   (3.23)
# Bias(b1-tilde) = beta2 * delta1-tilde
long  <- lm(log(wage) ~ educ + exper, data = wage1)   # includes x2 = exper
short <- lm(log(wage) ~ educ, data = wage1)           # omits exper
aux   <- lm(exper ~ educ, data = wage1)               # x2 on x1 -> delta1-tilde

b1_tilde <- coef(short)["educ"]
b1_hat   <- coef(long)["educ"]
b2_hat   <- coef(long)["exper"]
delta1   <- coef(aux)["educ"]
c(b1_tilde = b1_tilde, b1_hat_plus_b2_delta = b1_hat + b2_hat * delta1)  # equal!

# Direction of bias (Table 3.2), where bias sign = sign(beta2) * sign(corr(x1,x2)):
#               corr(x1,x2) > 0     corr(x1,x2) < 0
#  beta2 > 0    positive bias       negative bias
#  beta2 < 0    negative bias       positive bias
sign(b2_hat) * sign(cor(wage1$educ, wage1$exper))   # +1 = upward bias, -1 = downward


# ==============================================================================
# 4. VARIANCES, STANDARD ERRORS, GAUSS-MARKOV (Days 20-21)
# ==============================================================================
# Var(b_j) = sigma^2 / [SST_j * (1 - R_j^2)]
#   SST_j = sum (x_ij - xbar_j)^2          -> more variation in x_j = SMALLER var
#   R_j^2 = R^2 from regressing x_j on all OTHER regressors
#                                          -> more collinearity = LARGER var
#   sigma^2 larger (noisier u)             -> LARGER var;  larger n -> smaller var
# df = n - K - 1;  sigma2_hat = SSR/df;  se(b_j) = sigma_hat / sqrt(SST_j(1-R_j^2))
# Gauss-Markov: under MLR1-MLR5, OLS is BLUE.

reg <- lm(wage ~ educ + exper + tenure, data = wage1)

n   <- nrow(wage1)
K   <- 3
df  <- n - K - 1
df; reg$df.residual                                   # same

SSR        <- sum(reg$residuals^2)
sigma2_hat <- SSR / df
sigma_hat  <- sqrt(sigma2_hat)                        # "Residual standard error"
sigma_hat; summary(reg)$sigma

# Standard error of educ, piece by piece
SST_j <- sum((wage1$educ - mean(wage1$educ))^2)
aux_j <- lm(educ ~ exper + tenure, data = wage1)      # x_j on the OTHER x's
R2_j  <- summary(aux_j)$r.squared
se_educ <- sigma_hat / sqrt(SST_j * (1 - R2_j))
se_educ
summary(reg)$coefficients["educ", "Std. Error"]       # check against summary()

# Reusable version: se by hand for ANY regressor in ANY lm object
se_by_hand <- function(reg, var) {
  X      <- model.matrix(reg)
  xj     <- X[, var]
  others <- X[, colnames(X) != var, drop = FALSE]     # includes intercept
  aux    <- lm(xj ~ others - 1)
  SSTj   <- sum((xj - mean(xj))^2)
  R2j    <- 1 - sum(aux$residuals^2) / SSTj
  sig    <- sqrt(sum(reg$residuals^2) / reg$df.residual)
  se     <- sig / sqrt(SSTj * (1 - R2j))
  c(SSTj = SSTj, R2j = R2j, sigma_hat = sig, se_by_hand = se,
    se_summary = summary(reg)$coefficients[var, "Std. Error"])
}
se_by_hand(reg, "educ")
se_by_hand(reg, "exper")
se_by_hand(reg, "tenure")


# ==============================================================================
# 5. SAMPLING DISTRIBUTION OF OLS (Day 22)
# ==============================================================================
# MLR6: u ~ N(0, sigma^2)  =>  b_j ~ N(beta_j, Var(b_j))     (Thm 4.1)
# (b_j - beta_j)/se(b_j) ~ t_{n-K-1}                          (Thm 4.2)
# t-statistic for H0: beta_j = 0 is  t = b_j / se(b_j)

s <- summary(reg)$coefficients     # matrix: rows = variables, cols = Est, SE, t, p
s
s[2, 1]; s[2, 2]; s[2, 3]; s[2, 4]  # [row, column]
s[2, 1] / s[2, 2]                   # t by hand = s[2, 3]


# ==============================================================================
# 6-8. HYPOTHESIS TESTS, CRITICAL VALUES, P-VALUES, CIs (Days 23-26)
# ==============================================================================
# ---- Which critical value? (Section 9 of guide) ---------------------------------
# H1: beta_j > a_j    reject if t >  c    c = qt(1 - alpha,   df)
# H1: beta_j < a_j    reject if t <  c    c = qt(alpha,       df)   (negative)
# H1: beta_j != a_j   reject if |t| > c   c = qt(1 - alpha/2, df)

alpha <- 0.05
df    <- reg$df.residual
qt(1 - alpha, df)        # one-sided, upper tail
qt(alpha, df)            # one-sided, lower tail (negative)
qt(1 - alpha/2, df)      # two-sided
# Common alphas: 0.10, 0.05, 0.01
sapply(c(0.10, 0.05, 0.01), function(a)
  c(alpha = a, upper = qt(1 - a, df), lower = qt(a, df), two_sided = qt(1 - a/2, df)))

# ---- ONE FUNCTION THAT DOES THE WHOLE TEST ---------------------------------------
# H0: beta_j = a   vs   H1: "greater" (> a), "less" (< a), or "two.sided" (!= a)
test_beta <- function(reg, var, a = 0,
                      alternative = c("two.sided", "greater", "less"),
                      alpha = 0.05) {
  alternative <- match.arg(alternative)
  s    <- summary(reg)$coefficients
  est  <- s[var, "Estimate"]
  se   <- s[var, "Std. Error"]
  df   <- reg$df.residual
  t    <- (est - a) / se                                   # step 1: compute t
  crit <- switch(alternative,                              # step 2: critical value
                 greater   = qt(1 - alpha, df),
                 less      = qt(alpha, df),
                 two.sided = qt(1 - alpha / 2, df))
  reject <- switch(alternative,                            # step 3: compare
                   greater   = t > crit,
                   less      = t < crit,
                   two.sided = abs(t) > crit)
  pval <- switch(alternative,                              # p-value
                 greater   = 1 - pt(t, df),
                 less      = pt(t, df),
                 two.sided = 2 * (1 - pt(abs(t), df)))
  cat("H0: beta_", var, " = ", a, "   H1: ",
      switch(alternative, greater = ">", less = "<", two.sided = "!="), " ", a,
      "\n", sep = "")
  cat("estimate =", round(est, 4), "  se =", round(se, 4),
      "  t =", round(t, 4), "  df =", df, "\n")
  cat("alpha =", alpha, "  critical value =", round(crit, 4), "\n")
  cat("p-value =", round(pval, 4), "\n")
  cat(ifelse(reject, "=> REJECT H0", "=> FAIL TO REJECT H0"),
      "at the", alpha * 100, "% level\n\n")
  invisible(list(t = t, crit = crit, p = pval, reject = reject))
}

# ---- Example 4.1 (wage1): does experience raise wages? one-sided -----------------
reg41 <- lm(log(wage) ~ educ + exper + tenure, data = wage1)
summary(reg41)
test_beta(reg41, "exper", a = 0, alternative = "greater", alpha = 0.05)
test_beta(reg41, "exper", a = 0, alternative = "greater", alpha = 0.01)  # "significant at 1%?"

# ---- Example 4.2 (meap93): one-sided, lower tail ----------------------------------
reg42 <- lm(math10 ~ log(totcomp) + log(staff) + log(enroll) + lnchprg, data = meap93)
summary(reg42)
test_beta(reg42, "log(enroll)", a = 0, alternative = "less", alpha = 0.05)

# ---- Example 4.3 (gpa1): two-sided -------------------------------------------------
reg43 <- lm(colGPA ~ hsGPA + ACT + skipped, data = gpa1)
summary(reg43)
test_beta(reg43, "skipped", a = 0, alternative = "two.sided", alpha = 0.05)
test_beta(reg43, "ACT",     a = 0, alternative = "two.sided", alpha = 0.05)

# ---- Example 4.4 (campus): H0: beta = 1 vs H1: beta > 1 ----------------------------
reg44 <- lm(log(crime) ~ log(enroll), data = campus)
summary(reg44)
test_beta(reg44, "log(enroll)", a = 1, alternative = "greater", alpha = 0.05)

# ---- Example 4.5 (hprice2): H0: beta = -1 vs H1: beta != -1 -------------------------
reg45 <- lm(log(price) ~ log(nox) + log(dist) + rooms + stratio, data = hprice2)
summary(reg45)
test_beta(reg45, "log(nox)", a = -1, alternative = "two.sided", alpha = 0.05)

# NOTE: the "t value" column of summary() tests beta_j = 0 ONLY.
# For any other a_j you must compute t = (b_j - a_j)/se yourself (done above).

# ---- p-values -----------------------------------------------------------------------
# a_j = 0, two-sided: the Pr(>|t|) column of summary().
summary(reg43)$coefficients[, "Pr(>|t|)"]
# General two-sided p-value for any a_j:
est <- coef(reg45)["log(nox)"]
se  <- summary(reg45)$coefficients["log(nox)", "Std. Error"]
t   <- (est - (-1)) / se
2 * (1 - pt(abs(t), df = reg45$df.residual))
# One-sided p-values:
1 - pt(t, reg45$df.residual)     # H1: beta > a
pt(t, reg45$df.residual)         # H1: beta < a
# Rule: reject H0 if alpha > p.  Smaller p = stronger evidence against H0.

# ---- Confidence intervals -------------------------------------------------------------
confint(reg43, level = 0.95)
confint(reg43, level = 0.99)     # wider: bigger critical value
# By hand: b_j +/- c * se(b_j),  c = qt(1 - alpha/2, df)
ci_by_hand <- function(reg, var, level = 0.95) {
  s  <- summary(reg)$coefficients
  b  <- s[var, "Estimate"]; se <- s[var, "Std. Error"]
  cc <- qt(1 - (1 - level) / 2, reg$df.residual)
  c(lower = b - cc * se, estimate = b, upper = b + cc * se, crit = cc)
}
ci_by_hand(reg43, "skipped", 0.95)
ci_by_hand(reg43, "skipped", 0.99)

# CI <-> test connection (two-sided):
# a_j INSIDE the 95% CI  => fail to reject H0: beta_j = a_j at 5%
# a_j OUTSIDE the CI     => reject
# p < 0.05  <=> 0 is NOT in the 95% CI;   p > 0.05 <=> 0 IS in it.
ci <- ci_by_hand(reg45, "log(nox)", 0.95)
a_j <- -1
a_j >= ci["lower"] & a_j <= ci["upper"]   # TRUE = fail to reject at 5%


# ==============================================================================
# DEMOS (Days 23-24): t-stats under H0 vs. under an alternative
# ==============================================================================
set.seed(377)
tstats <- function(beta1, n, reps = 3000) {
  replicate(reps, {
    xs <- rnorm(n)
    ys <- 1 + beta1 * xs + rnorm(n)
    summary(lm(ys ~ xs))$coefficients[2, 3]
  })
}
t_H0     <- tstats(beta1 = 0,   n = 30)    # H0 true: piles up around 0
t_alt_30 <- tstats(beta1 = 0.3, n = 30)    # alternative: drifts away from 0
t_alt_200<- tstats(beta1 = 0.3, n = 200)   # drifts further as n grows
c(mean(t_H0), mean(t_alt_30), mean(t_alt_200))
# Rejection rate under H0 should be ~ alpha (this IS the definition of alpha):
mean(abs(t_H0) > qt(0.975, 28))            # ~ 0.05
# Power grows with n:
mean(abs(t_alt_30)  > qt(0.975, 28))
mean(abs(t_alt_200) > qt(0.975, 198))
par(mfrow = c(1, 3))
hist(t_H0,      breaks = 40, main = "H0 true, n=30",     xlim = c(-4, 12))
hist(t_alt_30,  breaks = 40, main = "beta=0.3, n=30",    xlim = c(-4, 12))
hist(t_alt_200, breaks = 40, main = "beta=0.3, n=200",   xlim = c(-4, 12))
par(mfrow = c(1, 1))


# ==============================================================================
# 10. QUICK R REFERENCE (from the guide)
# ==============================================================================
# lm(), log(), exp(); mean(), sd(), nrow()
# summary(reg)$r.squared
# reg$coefficients[2]      reg$residuals       reg$df.residual
# sum((x - mean(x))^2)     # SST
# s <- summary(reg)$coefficients;  s[2, 3]   # [row, column]
# qt(...) critical values; pt(...) p-values; confint(reg, level = 0.95)
#
# Final reminder: round answers to the hundredths place, but keep unrounded
# coefficients in R until the last step.

# ==============================================================================
# 11. Example Questions
# ==============================================================================

# EXAM CODE WOOOOOOP
# Q1
# Define the values of X
x <- c(2.8, 8.4, 5.9, 6.4)
# Define the corresponding probabilities
p <- c(1/3, 1/3, 1/6, 1/6)
# Compute E[X]
EX <- sum(x * p)
# Compute E[X^2]
EX2 <- sum((x)^2 * p)
EX2

# Q2
x <- c(2.5, 3.5, 3.5)
P <- c(1/2, 1/4, 1/4)
expectedvalue = sum(x * P)
varx = sum((x)^2 * P) - (sum(x * P)^2)
sqrt(0.25)

# Q3
x <- c(8.0, 5.5, 7.0)
y <- c(4.5, 10.0, 5.9)
P <- c(1/2, 1/4, 1/4)
cor(x,y)

# Q4
library(wooldridge)
View(card)
regcard = lm(log(wage) ~ educ + log(IQ) + exper + expersq, data = card)
b0 = regcard$coefficients[1]
b1 = regcard$coefficients[2]
b2 = regcard$coefficients[3]
b3 = regcard$coefficients[4]
b4 = regcard$coefficients[5]
exp(b0 + b1 * 13 + b2 * log(99) + b3 * 9 + b4 * (9^2))
b1 * 5

# Q5
0.3513995  * 100

# Q6
regcard$coefficients[3]
b2 * 14

# Q7
summary(regcard)$r.squared

# Q10
educmonths = card$educ * 12
regcardmonth = lm(log(wage) ~ educmonths + log(IQ) + exper + expersq, data = card)
regcardmonth$coefficients

# Q11
# Suppose that we run a regression with 2 independent variables and recover residuals 7, -5, -9, 7, -7
# What is the standard error of the regression?
SER = 7^2 + (-5)^2 + (-9)^2 + 7^2 + (-7)^2 # 253
df = 5 - 2 - 1
sqrt(SER/df)

# Q12
sigma_hat <- 10
SST_j <- 19
R2_j <- 0.45

SE_beta_j <- sigma_hat / sqrt((1 - R2_j) * SST_j)
SE_beta_j



# Q13
nrow(wage2)
sum(wage2$IQ >= 120)
98/935
View(wage2)

# Q14
#average IQ of educ bigger or equal to 16
mean(wage2$IQ[wage2$educ >= 16])

# Q15
cor(wage2$IQ, wage2$wage)
cor(wage2$wage, wage2$IQ)

# Q17
B2hat = -4.5
weirdS = 5.3
B2hat * weirdS

# Q18
regprice = lm(log(price) ~ log(crime) + nox + rooms + radial, data = hprice2)
summary(regprice)
alpha <- 0.045
tval = -1.993
n <- nrow(hprice2)
k <- 4
df <- n-k-1
c <- qt(1-alpha/2, df=df)
# Solving for whether we reject or fail to reject H0:
abs(tval) > c
abs(tval)

# Q19
c

# Q20
pval <- 2*(1-pt(abs(tval), df = df))
alpha > pval
pval

# Q21
alpha = 0.006
c <- qt(1-alpha/2, df=df)
# Solving for whether we reject or fail to reject H0:
abs(tval) > c

# Q22
reg$fitted.values[100]

# Q23
mean(hprice2$price)


# Q24
tvalh = -1.993
alpha <- 0.026
n <- nrow(hprice2)
k <- 4
df <- n-k-1
c <- qt(alpha, df=df)
# Solving for whether we reject or fail to reject H0:
tvalh < c
tvalh
c

# Q25
C25 = qt(0.05, df = 12)
C25

# Q26
SSE <- (n-1)*var(regprice$fitted.values)
SSE

# Q27 
p <- 0.95
confint(regprice, level = p)
# b3 and upper
3.312184e-01 / 100
