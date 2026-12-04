library(IBGS)

# Rao-Blackwellised inclusion and model probabilities and the model-averaging
# weights of glmGibbs.  A p = 6 gaussian design is small enough to enumerate:
# the exact target exp(-k SIC) over the 63 non-empty models gives the exact
# inclusion probabilities, which both estimators must reproduce.
set.seed(11)
n <- 80
p <- 6
x <- matrix(rnorm(n * p), n, p)
y <- as.numeric(x[, 1] - 0.4 * x[, 2] + 0.25 * x[, 3] + rnorm(n))

models <- as.matrix(expand.grid(rep(list(0:1), p)))[-1, ]
m2ll <- apply(models, 1, function(g) {
  f <- lm.fit(cbind(1, x[, g == 1, drop = FALSE]), y)
  n * log(sum(f$residuals^2) / n) + n * (log(2 * pi) + 1)
})
sic <- m2ll + rowSums(models) * log(p) * log(log(n))
w <- exp(-0.5 * (sic - min(sic)))
w <- w / sum(w)
pi.exact <- colSums(models * w)

fit <- glmGibbs(y, x, criterion = "SIC", n.draws = 3000, n.models = Inf)
stopifnot(length(fit$marginal.prob.rb) == p)
stopifnot(max(abs(fit$marginal.prob.rb - pi.exact)) < 0.02)
stopifnot(max(abs(fit$marginal.prob - pi.exact)) < 0.05)

# n.models = Inf keeps every recorded model: frequencies sum to one, and the
# Rao-Blackwellised masses of the recorded models plus the unvisited mass do too
stopifnot(abs(sum(fit$model.freq) - 1) < 1e-12)
stopifnot(length(fit$model.prob.rb) == fit$n.models)
stopifnot(all(fit$model.prob.rb >= 0))
stopifnot(abs(sum(fit$model.prob.rb) + fit$rb.unvisited - 1) < 1e-10)
stopifnot(fit$rb.unvisited >= -1e-12, fit$rb.unvisited < 0.05)

# the averaging weights
b.freq <- coef(fit, average = TRUE, weights = "frequency")
stopifnot(isTRUE(all.equal(as.numeric(b.freq), as.numeric(fit$coef %*% fit$model.freq))))
b.rb <- coef(fit, average = TRUE, weights = "rb")
wr <- fit$model.prob.rb / sum(fit$model.prob.rb)
stopifnot(isTRUE(all.equal(as.numeric(b.rb), as.numeric(fit$coef %*% wr))))
stopifnot(isTRUE(all.equal(predict(fit, x, weights = "frequency"),
                           as.numeric(cbind(1, x) %*% b.freq))))
stopifnot(inherits(try(predict(fit, weights = "rb"), silent = TRUE), "try-error"))

# a binomial run returns the same components
set.seed(12)
yb <- rbinom(n, 1, plogis(1.5 * x[, 1]))
fb <- glmGibbs(yb, x, family = "binomial", criterion = "SIC", n.draws = 200, n.models = Inf)
stopifnot(all(fb$marginal.prob.rb >= 0 & fb$marginal.prob.rb <= 1))
stopifnot(abs(sum(fb$model.prob.rb) + fb$rb.unvisited - 1) < 1e-10)

# RB-split: the option adds rb.unvisited.split without changing the chain
set.seed(13)
f0 <- glmGibbs(y, x, criterion = "SIC", n.draws = 400, n.models = Inf)
set.seed(13)
f1 <- glmGibbs(y, x, criterion = "SIC", n.draws = 400, n.models = Inf, rb.split = TRUE)
stopifnot(is.null(f0$rb.unvisited.split))
stopifnot(identical(f0$marginal.prob, f1$marginal.prob))
stopifnot(identical(f0$model.prob.rb, f1$model.prob.rb))
stopifnot(identical(f0$rb.unvisited, f1$rb.unvisited))
stopifnot(is.numeric(f1$rb.unvisited.split), length(f1$rb.unvisited.split) == 1)
stopifnot(f1$rb.unvisited.split > -0.01, f1$rb.unvisited.split < 0.1)

## averaged predictions of binomial / poisson fits are response-scale averages (IBGS 1.1.0)
set.seed(7)
xb <- matrix(rnorm(150 * 6), 150); yb <- rbinom(150, 1, plogis(xb[, 1] - xb[, 2]))
for (fam in c("binomial", "poisson")) {
  yy <- if (fam == "binomial") yb else rpois(150, exp(0.3 * xb[, 1]))
  fb <- glmGibbs(yy, xb, max.size = 6, n.draws = 300, family = fam, criterion = "SIC", n.models = Inf)
  inv <- if (fam == "binomial") plogis else exp
  xn <- matrix(rnorm(20 * 6), 20)
  for (wt in c("ic", "frequency", "rb")) {
    w <- switch(wt, ic = exp(-fb$inv.temp * (fb$model.ic - min(fb$model.ic))),
                frequency = fb$model.freq, rb = fb$model.prob.rb); w <- w / sum(w)
    man <- drop(inv(cbind(1, xn) %*% fb$coef) %*% w)
    stopifnot(all.equal(predict(fb, xn, weights = wt), man, tolerance = 1e-12))
    lin <- drop(cbind(1, xn) %*% (fb$coef %*% w))
    stopifnot(all.equal(predict(fb, xn, type = "link", weights = wt), lin, tolerance = 1e-12))
  }
  man.tr <- drop(inv(cbind(1, xb) %*% fb$coef) %*% (w <- {v <- exp(-fb$inv.temp * (fb$model.ic - min(fb$model.ic))); v / sum(v)}))
  stopifnot(all.equal(fitted(fb), man.tr, tolerance = 1e-12), all.equal(predict(fb), man.tr, tolerance = 1e-12))
  stopifnot(all.equal(predict(fb, xn, average = FALSE, model = 2), drop(inv(cbind(1, xn) %*% fb$coef[, 2]))))
}
cat("response-scale averaging OK\n")

# predict() with newdata = NULL: the stored default average equals recomputation on
# the training predictors, and settings the object does not store stop with an
# error instead of returning the default average (bug before IBGS 1.1.0)
set.seed(5)
xb <- matrix(rnorm(150 * 8), 150, 8)
yb <- rbinom(150, 1, plogis(xb[, 1] - 0.8 * xb[, 2] + 0.5 * xb[, 3]))
fb <- glmGibbs(yb, xb, criterion = "SIC", family = "binomial", n.draws = 300, n.models = Inf)
stopifnot(isTRUE(all.equal(predict(fb), predict(fb, xb))))
stopifnot(isTRUE(all.equal(predict(fb, type = "link"), predict(fb, xb, type = "link"))))
fails <- function(expr) inherits(tryCatch(expr, error = function(e) e), "error")
stopifnot(fails(predict(fb, n.models = 3)), fails(predict(fb, average = FALSE, model = 2)),
          fails(predict(fb, type = "link", n.models = 3)), fails(predict(fb, weights = "rb")))
