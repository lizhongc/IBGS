library(IBGS)

# Regression test for the accept-path re-fit of a batch-scored proposal
# (binomial/poisson).  A predictor of very small magnitude makes the enlarged
# model fail the exact re-fit's absolute pivot floor while the batch's relative
# margin passes, so the sampler must reject that move -- never commit a one-step
# or stale coefficient vector, and never record a criterion that is not a
# converged fit.  The printed trajectory below is pinned by test-refit.Rout.save
# and changes if that rejection regresses.
set.seed(4001)
n <- 60
p <- 150
x <- matrix(rnorm(n * p), n, p)
b <- c(rep(3, 3), rep(0, p - 3))
x[, 1] <- x[, 1] * 1e-4      # tiny magnitude ...
b[1]   <- b[1] * 1e4         # ... compensated, so the signal is unchanged
eta <- pmax(pmin(as.vector(x %*% b), 30), -30)
y <- rbinom(n, 1, 1 / (1 + exp(-eta)))

set.seed(20260727)
fit <- glmGibbs(y, x, family = "binomial", criterion = "exBIC", ebic.gamma = 1,
                max.size = 30, n.draws = 150)
stopifnot(all(is.finite(fit$ic.trace)))
print(fit$selected.vars)
print(round(sum(fit$marginal.prob), 4))
print(names(which(fit$marginal.prob > 0.5)))
print(round(range(fit$ic.trace), 4))
