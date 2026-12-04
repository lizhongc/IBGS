library(IBGS)

# lmeGibbs with SIC: the criterion and the Rao-Blackwellised inclusion and model
# probabilities.  A p = 6 random-intercept design with the variance components held
# (Z + varcomp) is small enough to enumerate: each model's criterion is its GLS fit
# under V = sigma2e I + sigma2b Z Z', which gives the exact target exp(-k SIC) and
# its inclusion probabilities, which both estimators must reproduce.  Every score of
# the lme sampler is an exact fit, so the Rao-Blackwellised estimate has no bias.
set.seed(31)
g <- 15
ng <- 8
n <- g * ng
p <- 6
grp <- gl(g, ng)
x <- matrix(rnorm(n * p), n, p)
y <- as.numeric(x[, 1] - 0.5 * x[, 2] + 0.3 * x[, 3]) + rnorm(g, sd = 0.8)[grp] + rnorm(n)
Z <- model.matrix(~ grp - 1)
vc <- list(sigma2b = 0.64, sigma2e = 1)

V <- vc$sigma2e * diag(n) + vc$sigma2b * tcrossprod(Z)
U <- chol(V)
ys <- backsolve(U, y, transpose = TRUE)
Ds <- backsolve(U, cbind(1, x), transpose = TRUE)
ldv <- 2 * sum(log(diag(U)))
models <- as.matrix(expand.grid(rep(list(0:1), p)))[-1, ]
m2 <- apply(models, 1, function(m) {
  rss <- sum(lm.fit(Ds[, c(TRUE, m == 1), drop = FALSE], ys)$residuals^2)
  n * (log(2 * pi * rss / n) + 1) + ldv
})
sic <- m2 + rowSums(models) * log(p) * log(log(n))

for (k in c(0.5, 1)) {
  w <- exp(-k * (sic - min(sic)))
  w <- w / sum(w)
  pi.exact <- colSums(models * w)
  set.seed(3)
  fit <- lmeGibbs(y, x, Z = Z, varcomp = vc, criterion = "SIC", inv.temp = k,
                  max.size = p, n.draws = 4000, n.models = Inf)
  stopifnot(abs(fit$model.ic[1] - min(sic)) < 1e-6)
  stopifnot(length(fit$marginal.prob.rb) == p)
  stopifnot(max(abs(fit$marginal.prob.rb - pi.exact)) < 0.02)
  stopifnot(max(abs(fit$marginal.prob - pi.exact)) < 0.05)
  stopifnot(abs(sum(fit$model.freq) - 1) < 1e-12)
  stopifnot(length(fit$model.prob.rb) == fit$n.models, all(fit$model.prob.rb >= 0))
  stopifnot(abs(sum(fit$model.prob.rb) + fit$rb.unvisited - 1) < 1e-10)
}

# Rao-Blackwellised averaging weights work for the lme family
b.rb <- coef(fit, average = TRUE, weights = "rb")
stopifnot(length(b.rb) == p + 1, all(is.finite(b.rb)))

# lmeIBGS accepts SIC
set.seed(5)
fi <- lmeIBGS(y, x, group = grp, criterion = "SIC", block.size = 3, n.keep = 3,
              n.refine = 1, n.draws = 100)
stopifnot(fi$criterion == "SIC", length(fi$marginal.prob) == p)
