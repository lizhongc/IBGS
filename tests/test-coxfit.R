library(IBGS)

# Regression test for the Cox Newton fit from a warm start with large
# coefficients.  Three strong predictors (log hazard ratios 3, -3, 5) and a
# nearly flat acceptance (inv.temp tiny) make coxGibbs visit every subset,
# including those reached by dropping a large-coefficient predictor, where a
# full Newton step from the warm start overshoots.  Without step-halving such a
# fit stalled with |eta| at the clamp and a criterion far above that of the
# null model (before IBGS 1.1.0: about 17000 against a bound of about 2000).  A fitted
# model's -2 log partial likelihood can never exceed the null model's,
# 2 * sum over events of log(risk-set size) for untied times, so every
# recorded criterion must stay below that plus the largest penalty.
set.seed(1)
n <- 300
x <- matrix(rnorm(n * 3), n, 3)
lp <- drop(x %*% c(3, -3, 5))
t0 <- (-log(runif(n)) / (0.5^5 * exp(lp)))^(1 / 5)
cc <- runif(n, 0, 10)
time <- pmin(t0, cc)
status <- as.numeric(t0 <= cc)
ev <- status[order(time, decreasing = TRUE)] == 1
bound <- 2 * sum(log(seq_len(n))[ev]) + log(sum(status)) * 3

set.seed(1)
fit <- coxGibbs(time, status, x, criterion = "BIC", inv.temp = 1e-4, n.draws = 300)
stopifnot(all(is.finite(fit$ic.trace)), all(fit$ic.trace <= bound))
print(sum(fit$ic.trace > bound))
print(round(min(fit$ic.trace), 2))
