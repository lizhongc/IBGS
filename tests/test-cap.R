library(IBGS)
source("helper-sim.R")

# The default size cap (max.size = NULL) of the Gibbs samplers is the abess rule
# round(n / (log(log n) log p)) held in [2, p]; ncol(x) still gives no cap.  The fit
# records the cap, the expected size under the criterion's implied Bernoulli prior
# and the share of recorded models at the cap, and warns when the cap binds.
cap <- function(n, p) as.integer(min(p, max(2, round(n / (log(log(n)) * log(p))))))
catch_warn <- function(expr) {
  w <- character(0)
  val <- withCallingHandlers(expr, warning = function(m) {
    w <<- c(w, conditionMessage(m))
    invokeRestart("muffleWarning")
  })
  list(value = val, warnings = w)
}

set.seed(31)
d <- sim_gauss()                                   # n = 80, p = 40
fit <- glmGibbs(d$y, d$x, criterion = "SIC", n.draws = 100)
stopifnot(identical(fit$max.size, cap(80, 40)), fit$max.size == 15L)
stopifnot(all(colSums(fit$coef[-1, , drop = FALSE] != 0) <= fit$max.size))
stopifnot(fit$at.cap >= 0, fit$at.cap <= 1)
# implied prior: theta = r / (1 + r), r = exp(-(c - log n) / 2), c = log p log log n
r <- exp(-(log(40) * log(log(80)) - log(80)) / 2)
stopifnot(abs(fit$prior.size - 40 * r / (1 + r)) < 1e-12)

# ncol(x) keeps the uncapped sampler
fu <- glmGibbs(d$y, d$x, criterion = "SIC", n.draws = 50, max.size = ncol(d$x))
stopifnot(fu$max.size == 40L)

# AICc has no constant penalty per predictor: no implied prior size
fa <- glmGibbs(d$y, d$x, criterion = "AICc", n.draws = 50)
stopifnot(is.na(fa$prior.size))

# a binding cap (BIC prior expects p / 2 = 20 predictors, cap 2, three strong
# signals) warns and names the share at the cap
cw <- catch_warn(glmGibbs(d$y, d$x, criterion = "BIC", n.draws = 100, max.size = 2))
stopifnot(cw$value$at.cap >= 0.1, length(cw$warnings) == 1,
          grepl("conditional on the cap", cw$warnings))

# cox and lme samplers use the same default
set.seed(32)
dc <- sim_cox()                                    # n = 60, p = 20
fc <- coxGibbs(dc$time, dc$status, dc$x, criterion = "BIC", n.draws = 60)
stopifnot(identical(fc$max.size, cap(60, 20)))
set.seed(33)
dl <- sim_lme()                                    # n = 80, p = 24
fl <- lmeGibbs(dl$y, dl$x, group = dl$group, criterion = "BIC", n.draws = 60)
stopifnot(identical(fl$max.size, cap(80, 24)), !is.null(fl$at.cap))
