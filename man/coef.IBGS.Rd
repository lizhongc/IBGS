\name{coef.IBGS}
\alias{coef.IBGS}
\title{Coefficients of an IBGS fit}
\usage{
\method{coef}{IBGS}(object, model = 1, average = FALSE, n.models = object$n.models,
  weights = c("ic", "frequency", "rb"), ...)
}
\arguments{
\item{object}{an \code{"IBGS"} result}

\item{model}{which retained model (1 = best by criterion), used when
\code{average = FALSE}}

\item{average}{average over the top \code{n.models} instead of a single model}

\item{n.models}{number of top models to average when \code{average = TRUE}}

\item{weights}{the model weights when \code{average = TRUE}: \code{"ic"} (the
default) gives each retained model weight proportional to
\code{exp(-inv.temp * (IC - min IC))}, the target probabilities renormalised over
the retained models; \code{"frequency"} uses the visit frequencies
(\code{model.freq}), which with every visited model retained
(\code{n.models = Inf} in \code{\link{glmGibbs}}) give the ergodic average over
the recorded sweeps; \code{"rb"} uses the Rao-Blackwellised model probabilities
(\code{model.prob.rb}, \code{\link{glmGibbs}} only).  All are renormalised over
the models averaged.}

\item{...}{ignored}
}
\value{
a named numeric vector of coefficients
}
\description{
Returns the coefficient vector of one of the retained top models, or the
model-averaged coefficient vector (by default criterion weights over the best
\code{n.models}, the same weighting \code{\link{predict.IBGS}} uses; see
\code{weights}).  The
vector is named by the predictors (with \code{"(Intercept)"} first for the
families that carry an intercept).
}
