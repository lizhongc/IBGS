\name{coxGibbs}
\alias{coxGibbs}
\title{The restricted Gibbs sampler for the Cox model}
\usage{
coxGibbs(
  y,
  status,
  x,
  max.size = NULL,
  permute = TRUE,
  n.models = 10,
  threshold = 0.9,
  n.draws = 1000,
  inv.temp = 0.5,
  ebic.gamma = 1,
  criterion = c("SIC", "AIC", "BIC", "AICc", "exBIC"),
  weights = NULL,
  cor.check = NULL,
  exact.chain = FALSE
)
}
\arguments{
\item{y}{the event/censoring time (a non-negative numeric vector)}

\item{status}{the event indicator: 1 = event (death), 0 = censored}

\item{x}{the predictors}

\item{max.size}{the maximal number of predictors in a candidate model.
\code{NULL} (default) uses the size cap of abess (Zhu et al., 2020),
\code{round(n / (log(log(n)) * log(p)))} held in \code{[2, p]}; \code{ncol(x)}
gives no cap.  With a criterion whose penalty is constant per predictor the
target at \code{inv.temp = 0.5} is BIC (with the event count as sample size) combined with an independent Bernoulli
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
\code{ebic.gamma > 1 - log(d)/(2 log(p))} (Chen and Chen, 2012), so the
supplied value is held in \code{[max(0, 1 - log(d)/(2 log(p))), 1]}: a
smaller value is raised to that floor and a larger one lowered to 1, with a
message reporting the change.  \code{d} is the number of events, the
effective sample size the Cox criterion penalises with.}

\item{criterion}{the model selection criterion: SIC (the default), AIC, BIC, AICc or exBIC.
SIC is the criterion of abess (Zhu et al., 2020), \code{-2 log PL + m log(p)
log(log(d))} for a model with \code{m} predictors, with the number of events
\code{d} as the sample size, as for the other Cox criteria.}

\item{weights}{optional prior case weights (length \code{nrow(x)}); defaults
to all ones}

\item{cor.check}{optional correlation threshold; \code{NULL} (default) skips the
check.  A scalar such as \code{0.9999} runs an O(p^2) scan of the predictors
and stops if any pair has absolute correlation above it (naming the
offenders), since near-duplicate columns destabilise the fits.}

\item{exact.chain}{if \code{TRUE}, add the second stage of delayed acceptance
(Christen and Fox, 2005), so the chain's stationary distribution is exactly
proportional to \code{exp(-inv.temp * IC)} although additions are scored by one
Newton step (see Details).  An accepted addition is kept with a correction that
is 1 whenever the one-step criterion is not below the exact one; an accepted
removal needs one extra Newton step, the one-step score of adding the predictor
back.  \code{marginal.prob.rb} and \code{model.prob.rb} still use the one-step
score.  Default \code{FALSE}.}
}
\value{
an object of class \code{"IBGS"} summarising the search, with
  components \code{marginal.prob} (the marginal inclusion probability of each
  predictor), \code{selected.vars} (the names of the predictors above
  \code{threshold}), \code{var.names}, \code{coef} (the coefficient matrix of the top
  \code{n.models} models), \code{model.ic} and \code{model.freq} (the criterion
  and visit frequency of each top model), \code{ic.trace} (the criterion at
  every generation), \code{criterion} (the criterion name), \code{max.size} (the size cap used), \code{prior.size} (the expected number
  of predictors under the Bernoulli prior implied by the criterion, \code{NA} for
  AICc), \code{at.cap} (the share of recorded models at the cap),
  \code{marginal.prob.rb} (the Rao-Blackwellised inclusion probability: the
  full conditional probability of inclusion, computed from the proposal's score
  before the accept step, averaged over the recorded visits to each predictor),
  \code{model.prob.rb} (the Rao-Blackwellised probability of each top model, from
  the same conditionals split between the two models of each visit, averaged over
  the \code{n.draws * p} visits; \code{NA} if the model table exceeds about 4
  million models) and \code{rb.unvisited} (one minus the total Rao-Blackwellised
  probability of the recorded models: the estimated probability of the models the
  chain never recorded).  Has \code{print}, \code{summary}, \code{coef} and
  \code{plot} methods; \code{predict} accepts \code{weights = "rb"}.
}
\description{
The standalone (non-block) Metropolis-within-Gibbs sampler for the Cox
proportional-hazards model that searches the model space directly over all
predictors, with the model size capped at \code{max.size}.  This is the
survival-analysis counterpart of \code{\link{glmGibbs}}: every candidate
Cox model is fitted by its Efron partial likelihood in a fast C routine
(\code{cox_gibbs_glm}), and the summary is assembled by refitting the top
models in C.  Intended for problems where the full design is
manageable; use \code{\link{coxIBGS}} in ultrahigh dimensions.
}
\details{
\code{coxGibbs} runs a single random-permutation Metropolis-within-Gibbs walk over the
inclusion indicators of all \code{p} predictors, with the model size capped at
\code{max.size} and no block screening, just as \code{\link{glmGibbs}} does for
the GLM families.  The acceptance rule \code{min(1, exp(inv.temp *
(IC.current - IC.proposed)))}, the four information criteria and the model
averaging over the
top \code{n.models} models are as described under \code{\link{glmIBGS}}; each
candidate is fitted by its Efron partial likelihood, the model has no intercept,
and the criteria use the number of events as the effective sample size.  Use
\code{\link{coxIBGS}} in ultrahigh dimensions.  The chain starts from the empty
model (no covariates) and grows, which avoids the ill-conditioned saturated start
where the criterion (notably AICc) can be degenerate.

As in \code{\link{glmGibbs}}, a proposed addition is scored by one Newton step
from the current fit, with a zero for the new coefficient, and the exact partial
likelihood at the stepped coefficients.  Those coefficients are a valid parameter
value, so this score is never below the converged criterion: it can only refuse
an addition that the exact score would accept.  Removals are fitted to
convergence, and an accepted addition is refitted to convergence before it
becomes the current model, so every recorded criterion is exact.  Without tied
event times the score reuses the current model's risk-set quantities and
information, so a candidate costs O(n q) for a model with q predictors.  The
default chain therefore targets \code{exp(-inv.temp * IC)} approximately; the
error is small and is largest when single predictors have very strong effects.
\code{exact.chain = TRUE} removes it from the chain (and so from
\code{marginal.prob} and \code{model.freq}) at little extra cost.  Scores are
cached per chain, so a proposal made again is not refitted.
}
\examples{
x <- matrix(rnorm(2000), ncol = 10)
eta <- x[, 1:3] \%*\% c(1, -1, 0.5)
time <- rexp(200, exp(eta))
status <- rbinom(200, 1, 0.8)
m.s <- coxGibbs(time, status, x, criterion = "BIC")
m.r <- coxGibbs(time, status, x, criterion = "SIC", n.models = Inf, exact.chain = TRUE)
round(cbind(freq = m.r$marginal.prob, rb = m.r$marginal.prob.rb), 3)

}
