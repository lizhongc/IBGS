\name{lmeGibbs}
\alias{lmeGibbs}
\title{The restricted Gibbs sampler for the linear mixed model (fixed-effect part)}
\usage{
lmeGibbs(
  y,
  x,
  group = NULL,
  Z = NULL,
  varcomp = NULL,
  V = NULL,
  max.size = NULL,
  permute = TRUE,
  n.models = 10,
  threshold = 0.9,
  n.draws = 1000,
  inv.temp = 0.5,
  ebic.gamma = 1,
  criterion = c("SIC", "AIC", "BIC", "AICc", "exBIC"),
  cor.check = NULL
)
}
\arguments{
\item{y}{the response variable}

\item{x}{the fixed-effect predictors}

\item{group}{a grouping factor (length \code{nrow(x)}) for a random
intercept.  Its variance ratio is estimated once by REML, from the full model
when \code{ncol(x) <= nrow(x) - 2} and the random intercept is identifiable
there (linearly dependent columns are dropped first), otherwise from the
intercept-only model; the fixed-effect search then holds it fixed.}

\item{Z}{a random-effects design matrix (general random part)}

\item{varcomp}{a list \code{list(sigma2b, sigma2e)} of variance components
used with \code{Z}}

\item{V}{the marginal covariance \code{V} (n x n), supplied directly}

\item{max.size}{the maximal number of fixed predictors in a candidate model.
\code{NULL} (default) uses the size cap of abess (Zhu et al., 2020),
\code{round(n / (log(log(n)) * log(p)))} held in \code{[2, p]}; \code{ncol(x)}
gives no cap.  With a criterion whose penalty is constant per predictor the
target at \code{inv.temp = 0.5} is BIC combined with an independent Bernoulli
prior on inclusion; when that prior expects more predictors than the cap allows
(\code{prior.size > max.size}) and at least 10\% of the recorded models sit at
the cap, a warning says so, because the inclusion probabilities are then
conditional on the cap.}

\item{permute}{the coordinate visiting order within each Gibbs sweep.
\code{TRUE} (default) draws a fresh random permutation each sweep, so every
predictor is updated exactly once per sweep (without replacement);
\code{FALSE} uses a fixed in-order systematic sweep.}

\item{n.models}{the number of top selected models, default is 10;
\code{Inf} keeps every distinct recorded model, so that \code{model.freq} and
\code{model.prob.rb} cover all visited models.}

\item{threshold}{the threshold to select the important predictors, default 0.9}

\item{n.draws}{the half number of generated samples, default is 1000}

\item{inv.temp}{the tuning parameter, default is 0.5}

\item{ebic.gamma}{the parameter for extended BIC, default is 1.  The
extended BIC is selection-consistent only for
\code{ebic.gamma > 1 - log(n)/(2 log(p))} (Chen and Chen, 2012), so the
supplied value is held in \code{[max(0, 1 - log(n)/(2 log(p))), 1]}: a
smaller value is raised to that floor and a larger one lowered to 1, with a
message reporting the change.}

\item{criterion}{the model selection criterion: SIC (the default), AIC, BIC, AICc or exBIC
(the criterion of abess, Zhu et al., 2020: \code{-2 logLik + m log(p) log(log(n))}
for a model with \code{m} predictors)}

\item{cor.check}{optional correlation threshold; \code{NULL} (default) skips the
check.  A scalar such as \code{0.9999} stops if any pair of predictors has
absolute correlation above it.}
}
\value{
an object of class \code{"IBGS"} summarising the search, with
  components \code{marginal.prob} (the marginal inclusion probability of each
  predictor), \code{selected.vars} (the names of the predictors above
  \code{threshold}), \code{var.names}, \code{coef} (the coefficient matrix of the top
  \code{n.models} models), \code{model.ic} and \code{model.freq} (the criterion
  and visit frequency of each top model), \code{ic.trace} (the criterion at
  every generation), \code{criterion} (the criterion name) and, when the random
  part is given via \code{group} or \code{Z} + \code{varcomp}, \code{re} (the
  random-effect BLUPs used for conditional prediction; a directly supplied
  \code{V} gives the fixed-effect fit without \code{re}), \code{max.size} (the size cap used), \code{prior.size} (the expected number
  of predictors under the Bernoulli prior implied by the criterion, \code{NA} for
  AICc), \code{at.cap} (the share of recorded models at the cap),
  \code{marginal.prob.rb} (the Rao-Blackwellised inclusion probability: the full
  conditional probability of inclusion at each recorded visit to a predictor,
  averaged over the visits; every candidate is fitted exactly, so it has no
  approximation error), \code{model.prob.rb} (the Rao-Blackwellised probability of
  each top model) and \code{rb.unvisited} (the estimated probability of the models
  the chain never recorded), as in \code{\link{glmGibbs}}.  Has \code{print},
  \code{summary}, \code{coef} and \code{plot} methods; \code{coef} and
  \code{predict} accept \code{weights = "rb"}.
}
\description{
The standalone (non-block) Metropolis-within-Gibbs sampler that selects the
fixed effects of a linear mixed model while holding the random part fixed.
With the random structure held, the marginal model is \code{y ~ N(X beta, V)}
with \code{V} fixed; whitening by \code{V = L Lt} reduces each candidate fit to
ordinary least squares on the whitened data, performed in a fast C routine.
The variance component(s) are estimated once (random-intercept case) or
supplied, and held fixed across all candidate models.  This is the mixed-model
counterpart of \code{\link{glmGibbs}}; use \code{\link{lmeIBGS}} in ultrahigh
dimensions.
}
\details{
\code{lmeGibbs} runs a single random-permutation Metropolis-within-Gibbs walk over the
inclusion indicators of all \code{p} fixed-effect predictors, with the model size
capped at \code{max.size} and no block screening, just as \code{\link{glmGibbs}}
does for the GLM families -- but on \emph{whitened} data.  With the random part
held fixed the marginal model is \code{y ~ N(X beta, V)} with \code{V} fixed;
whitening by \code{V = L Lt} reduces each candidate fit to ordinary least
squares.  The acceptance rule
\code{min(1, exp(inv.temp * (IC.current - IC.proposed)))},
the four information criteria and the model averaging over the top \code{n.models}
models are as described under \code{\link{glmIBGS}}; the variance component(s) are
estimated once (random-intercept case, by REML) or supplied, and held fixed.  Use
\code{\link{lmeIBGS}} in ultrahigh dimensions.  The chain starts from the empty
model (intercept only) and grows, which avoids the ill-conditioned saturated start
where the criterion (notably AICc) can be degenerate.

Specify the random part with exactly one of: \code{group} (a grouping factor
for a random intercept; its variance ratio is estimated once by REML),
\code{Z} + \code{varcomp}, or a marginal covariance \code{V}.
}
\examples{
x <- matrix(rnorm(1000), ncol = 10)
g <- gl(10, 10)
y <- rowSums(x[, 1:5]) + rnorm(10)[g] + rnorm(100)
fit <- lmeGibbs(y, x, group = g, criterion = "BIC")
}
