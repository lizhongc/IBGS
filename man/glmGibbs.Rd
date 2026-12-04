\name{glmGibbs}
\alias{glmGibbs}
\title{The restricted Gibbs sampler (linear model)}
\usage{
glmGibbs(
  y,
  x,
  max.size = NULL,
  permute = TRUE,
  n.models = 10,
  threshold = 0.9,
  n.draws = 1000,
  inv.temp = 0.5,
  ebic.gamma = 1,
  criterion = c("SIC", "AIC", "BIC", "AICc", "exBIC"),
  family = c("gaussian", "binomial", "poisson"),
  weights = NULL,
  cor.check = NULL,
  rb.split = FALSE,
  exact.chain = FALSE
)
}
\arguments{
\item{y}{the response variable}

\item{x}{the predictors}

\item{max.size}{the maximal number of predictors in a candidate model.
\code{NULL} (default) uses the size cap of abess (Zhu et al., 2020),
\code{round(n / (log(log(n)) * log(p)))} held in \code{[2, p]}; \code{ncol(x)}
gives no cap.  With a criterion whose penalty is constant per predictor the
target at \code{inv.temp = 0.5} is BIC combined with an independent Bernoulli
prior on inclusion; when that prior expects more predictors than the cap allows
(\code{prior.size > max.size}) and at least 10\% of the recorded models sit at
the cap, a warning says so, because the inclusion probabilities are then
conditional on the cap.  Must be at least 2: the sampler flips one predictor
at a time and never visits the empty model, so with \code{max.size = 1} it could
not move between one-predictor models.}

\item{permute}{the coordinate visiting order within each Gibbs sweep.
\code{TRUE} (default) draws a fresh random permutation each sweep, so every
predictor is updated exactly once per sweep (without replacement);
\code{FALSE} uses a fixed in-order systematic sweep.}

\item{n.models}{the number of top models retained (by criterion), default is 10;
\code{Inf} retains every distinct model recorded (at most \code{n.draws}), so
that \code{model.freq} and \code{model.prob.rb} cover all visited models.}

\item{threshold}{the threshold to select the important predictors, default 0.9}

\item{n.draws}{the half number of generated samples, default is 1000}

\item{inv.temp}{the tuning parameter, default is 0.5}

\item{ebic.gamma}{the parameter for extended BIC, default is 1.  The
extended BIC is selection-consistent only for
\code{ebic.gamma > 1 - log(n)/(2 log(p))} (Chen and Chen, 2012), so the
supplied value is held in \code{[max(0, 1 - log(n)/(2 log(p))), 1]}: a
smaller value is raised to that floor and a larger one lowered to 1, with a
message reporting the change.}

\item{criterion}{the model selection criterion: SIC (the default), AIC, BIC, AICc or exBIC.
SIC is the criterion of abess (Zhu et al., 2020, PNAS 117, 33117--33123):
\eqn{-2\log L + m \log(p) \log\log(n)} for a model with \eqn{m} predictors;
its per-predictor penalty lies between those of BIC and exBIC.}

\item{family}{the model family: "gaussian", "binomial" or "poisson"}

\item{weights}{optional prior weights (length \code{nrow(x)}); as in
\code{\link[stats]{glm}}.  For the binomial family \code{y} may be a fraction
(proportion of successes) with \code{weights} the number of trials.
Defaults to all ones.}

\item{cor.check}{optional correlation threshold; \code{NULL} (default) skips the
check.  A scalar such as \code{0.9999} runs an O(p^2) scan of the predictors
and stops if any pair has absolute correlation above it (naming the
offenders), since near-duplicate columns destabilise the fits.}

\item{rb.split}{if \code{TRUE}, also return \code{rb.unvisited.split}, the
RB-split estimate of the probability of the never-recorded models (Ghosh and
Clyde, 2011).  Default \code{FALSE}.}

\item{exact.chain}{binomial and poisson only.  If \code{TRUE}, add the second
stage of delayed acceptance (Christen and Fox, 2005) to the one-step scoring of
additions, so the chain targets \eqn{\exp(-k\,IC)}{exp(-k IC)} exactly.  An
addition passing the one-step test is re-fitted (as before) and accepted with a
correction that is 1 in the usual case; a removal passing the exact test needs one
extra IRLS step, the one-step score of adding the predictor back.  The extra cost
is small.  \code{marginal.prob.rb} and \code{model.prob.rb} still use the one-step
score.  Ignored for the gaussian family, whose fits are exact.  Default
\code{FALSE}, the earlier sampler.}
}
\value{
an object of class \code{"IBGS"} summarising the search, with
  components \code{marginal.prob} (the marginal inclusion probability of each
  predictor, its visit frequency over the recorded sweeps),
  \code{marginal.prob.rb} (the Rao-Blackwellised inclusion probability: the
  full conditional probability that the predictor is included given the
  others, \code{1 / (1 + exp(-inv.temp * (IC.out - IC.in)))}, averaged over the
  recorded visits to it; for binomial and poisson additions it uses the
  one-step score, see Details), \code{model.prob.rb} (the Rao-Blackwellised
  probability of each retained model: at every recorded visit to a predictor the
  full conditional is split between the model with and without it, and the
  masses are averaged over the \code{n.draws * p} visits), \code{rb.unvisited}
  (one minus the Rao-Blackwellised probability of all recorded models, an
  estimate of the probability of the models never recorded; both are \code{NA}
  if the model table exceeds about 4 million models), \code{rb.unvisited.split}
  (only with \code{rb.split = TRUE}: \code{rb.unvisited} uses the same draws to
  choose the recorded models and to estimate their probability, which biases
  their total up and \code{rb.unvisited} down; here the recorded draws are split
  into two halves, the models recorded in each half are weighted by the
  Rao-Blackwellised masses of the other half, and the two estimates are
  averaged.  It estimates the probability outside the models recorded by a run
  of \code{n.draws / 2}, which is larger than that for the full run), \code{selected.vars} (the names of the predictors above
  \code{threshold}), \code{var.names}, \code{coef} (the coefficient matrix of the top
  \code{n.models} models), \code{model.ic} and \code{model.freq} (the criterion
  and visit frequency of each top model), \code{ic.trace} (the criterion at
  every generation), \code{criterion} (the criterion name), \code{max.size} (the size cap used), \code{prior.size} (the expected number
  of predictors under the Bernoulli prior implied by the criterion, \code{NA} for
  AICc) and \code{at.cap} (the share of recorded models at the cap).  Has
  \code{print}, \code{summary}, \code{coef} and \code{plot} methods.
}
\description{
The standalone (non-block) Metropolis-within-Gibbs sampler that searches the
model space directly over all predictors, with the model size capped at
\code{max.size}.  Every candidate linear model is fitted by ordinary least
squares in a fast C routine (\code{gibbs_sampler_gaussian}); the summary is
assembled by refitting the top models in C to recover their coefficients.
Unlike
\code{\link{glmIBGS}}, this sampler does not split the predictors
into blocks and is intended for problems where the full design is manageable.
}
\details{
\code{glmGibbs} runs a single random-permutation Metropolis-within-Gibbs walk directly
over the inclusion indicators of all \code{p} predictors, with the model size
capped at \code{max.size}; there is no block screening or refinement.  The flip
acceptance rule \code{min(1, exp(inv.temp * (IC.current - IC.proposed)))}, the
four
information criteria (\code{AIC}, \code{BIC}, \code{AICc} and \code{exBIC}) and
the model averaging over the top \code{n.models} models are exactly as described
under \code{\link{glmIBGS}}, and each candidate is fitted in the same way
(gaussian by ordinary least squares, binomial and poisson by IRLS).  Because
every candidate fit may use all \code{p} predictors, this sampler is intended for
problems where the full design is manageable (\code{p} not much larger than
\code{n}); use \code{\link{glmIBGS}} in ultrahigh dimensions.  The chain starts
from the empty model (intercept only) and grows, which avoids the ill-conditioned
saturated start where the criterion (notably AICc) can be degenerate.

For binomial and poisson, a proposed addition is scored by one warm-started IRLS
step and a proposed removal by a full fit; accepted models are always refitted to
convergence.  When the current model is near separation (a fitted
\code{mu * (1 - mu)}, or poisson \code{mu}, below 0.001), its additions are also
scored by a full fit, since one step understates their gain there.  A model whose
full fit separates the data (a fitted probability within 1e-10 of 0 or 1, or a
fitted rate below 1e-10) has no maximum-likelihood estimate and no defined
criterion, and is treated as unfittable: the chain never moves to it.  A warning is given when the best model separates the data (fitted
probabilities numerically 0 or 1, or fitted rates numerically 0, as in
\code{\link[stats]{glm}}): BIC-type criteria then favour large near-separated
models, the chain runs slowly, and \code{criterion = "exBIC"} or a smaller
\code{max.size} is advisable.
}
\examples{
x <- matrix(rnorm(1000), ncol = 10)
y <- rowSums(x[,1:5]) + rnorm(100)
m.s <- glmGibbs(y, x, criterion = "BIC")

}
