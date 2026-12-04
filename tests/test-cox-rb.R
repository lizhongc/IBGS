library(IBGS)

# coxGibbs with SIC: the criterion, the Rao-Blackwellised inclusion and model
# probabilities, and the exact chain.  A p = 6 Cox design with untied event times
# is small enough to enumerate: the partial likelihood of each of the 63 non-empty
# models is maximised here in base R, which gives the exact target exp(-k SIC) and
# its inclusion probabilities, which both estimators of both chains must reproduce.
set.seed(21)
n <- 120
p <- 6
x <- matrix(rnorm(n * p), n, p)
ev <- rexp(n, exp(as.numeric(x[, 1] - 0.6 * x[, 2] + 0.3 * x[, 3])))
ce <- rexp(n, 0.3)
time <- pmin(ev, ce)
status <- as.integer(ev <= ce)
d <- sum(status)

# -2 log partial likelihood (untied times, so Efron = Breslow), maximised by optim
ord <- order(time, decreasing = TRUE)
m2pl <- function(b, xs) {
  eta <- as.numeric(xs %*% b)[ord]
  -2 * sum((eta - log(cumsum(exp(eta))))[status[ord] == 1])
}
models <- as.matrix(expand.grid(rep(list(0:1), p)))[-1, ]
m2 <- apply(models, 1, function(g) {
  xs <- x[, g == 1, drop = FALSE]
  optim(rep(0, ncol(xs)), m2pl, xs = xs, method = "BFGS",
        control = list(reltol = 1e-12, maxit = 500))$value
})
sic <- m2 + rowSums(models) * log(p) * log(log(d))

q <- 6
for (k in c(0.5, 1)) {
  w <- exp(-k * (sic - min(sic)))
  w <- w / sum(w)
  pi.exact <- colSums(models * w)
  for (ex in c(FALSE, TRUE)) {
    set.seed(3)
    fit <- coxGibbs(time, status, x, criterion = "SIC", inv.temp = k, max.size = q,
                    n.draws = 4000, n.models = Inf, exact.chain = ex)
    # the recorded criterion of the best model is the enumerated minimum
    stopifnot(abs(fit$model.ic[1] - min(sic)) < 1e-6)
    stopifnot(length(fit$marginal.prob.rb) == p)
    stopifnot(max(abs(fit$marginal.prob.rb - pi.exact)) < 0.02)
    stopifnot(max(abs(fit$marginal.prob - pi.exact)) < 0.05)
    # every recorded model is kept: frequencies sum to one, and the
    # Rao-Blackwellised masses of the recorded models plus the unvisited mass do too
    stopifnot(abs(sum(fit$model.freq) - 1) < 1e-12)
    stopifnot(length(fit$model.prob.rb) == fit$n.models, all(fit$model.prob.rb >= 0))
    stopifnot(abs(sum(fit$model.prob.rb) + fit$rb.unvisited - 1) < 1e-10)
  }
}

# Rao-Blackwellised averaging weights work for the Cox family
b.rb <- coef(fit, average = TRUE, weights = "rb")
stopifnot(length(b.rb) == p, all(is.finite(b.rb)))
pr <- predict(fit, x[1:4, ], weights = "rb")
stopifnot(length(pr) == 4, all(pr > 0))

# tied event times take the general (Efron) path: the outputs stay valid
set.seed(4)
tt <- ceiling(time * 2) / 2
ft <- coxGibbs(tt, status, x, criterion = "SIC", max.size = q, n.draws = 500,
               n.models = Inf, exact.chain = TRUE)
stopifnot(all(ft$marginal.prob.rb >= 0), all(ft$marginal.prob.rb <= 1),
          abs(sum(ft$model.prob.rb) + ft$rb.unvisited - 1) < 1e-10)

# coxIBGS accepts SIC
set.seed(5)
fi <- coxIBGS(time, status, x, criterion = "SIC", block.size = 3, n.keep = 3,
              n.refine = 1, n.draws = 100)
stopifnot(fi$criterion == "SIC", length(fi$marginal.prob) == p)
