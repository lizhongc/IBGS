\name{predict.IBGS}
\alias{predict.IBGS}
\title{Predict method for an IBGS fit}
\usage{
\method{predict}{IBGS}(object, newdata = NULL, type = c("response", "link"),
  average = TRUE, n.models = object$n.models, model = 1,
  weights = c("ic", "frequency", "rb"), group.new = NULL, Z.new = NULL, ...)
}
\arguments{
\item{object}{an \code{"IBGS"} result from \code{\link{glmGibbs}},
\code{\link{glmIBGS}}, \code{\link{coxGibbs}}, \code{\link{coxIBGS}},
\code{\link{lmeGibbs}} or \code{\link{lmeIBGS}}}

\item{newdata}{new predictor data (a matrix or data frame with the original
predictor columns).  When \code{NULL} the model-averaged fitted values on the
training data are returned (see \code{\link{fitted.IBGS}}).}

\item{type}{\code{"response"} (the default, response scale) or \code{"link"}
(the linear-predictor scale). For binomial and poisson fits the averaged
\code{"response"} prediction is the weighted average of the models' fitted means,
\eqn{\sum_i w_i g^{-1}(x^T b_i)} (the model-averaging predictive mean); \code{"link"}
returns the averaged linear predictor \eqn{x^T \sum_i w_i b_i}, so
\code{g^{-1}} of it is the averaged-coefficient plug-in, which differs from the former
when the models disagree.}

\item{average}{average over the top \code{n.models} models (the default,
Bayesian-style model averaging) instead of using a single model.}

\item{n.models}{the number of top models to average over when
\code{average = TRUE}.}

\item{model}{which retained model to use when \code{average = FALSE}
(1 = the best by criterion).}

\item{weights}{the model weights when \code{average = TRUE}: \code{"ic"} (the
default) gives each retained model weight proportional to
\code{exp(-inv.temp * (IC - min IC))}, the target probabilities renormalised over
the retained models; \code{"frequency"} uses the visit frequencies
(\code{model.freq}), which with every visited model retained
(\code{n.models = Inf} in \code{\link{glmGibbs}}) give the ergodic average over
the recorded sweeps; \code{"rb"} uses the Rao-Blackwellised model probabilities
(\code{model.prob.rb}, \code{\link{glmGibbs}} only).  All are renormalised over
the models averaged.  With \code{newdata = NULL} only \code{"ic"} is available
(the stored fitted values); see Details.}

\item{group.new}{for an \code{lme} fit, the grouping factor of the new data;
when supplied the matching model-averaged random-intercept BLUP is added
(conditional prediction).  Unseen groups contribute 0 (the marginal mean).}

\item{Z.new}{for a general \code{lme} fit, the random-effects design of the
new data; when supplied \code{Z.new \%*\% b_hat} is added.}

\item{...}{ignored}
}
\value{
a numeric vector of predictions: the response scale for the GLM families
(probabilities in [0, 1] for binomial), the relative risk
\code{exp(x*beta)} for cox, and the fixed-effect mean -- optionally plus the
random-effect BLUP -- for lme.
}
\description{
Model-averaged prediction (the default) or single-model prediction on new data.
The top \code{n.models} models are averaged with the chosen weights.  For the
binomial and poisson families with \code{type = "response"} the average is taken
over the models' fitted means, \code{sum_i w_i g^{-1}(x b_i)}, the model-averaging
predictive mean; otherwise the linear predictors are averaged and, for
\code{type = "response"}, the inverse link is applied.  With \code{newdata = NULL}
the object holds only the default average (\code{average = TRUE},
\code{weights = "ic"}, all retained models) of the training data, which is
returned; any other setting stops with an error, and the training predictors must
be supplied as \code{newdata}.
}
\seealso{
\code{\link{fitted.IBGS}}, \code{\link{coef.IBGS}}
}
\examples{
x <- matrix(rnorm(1000), ncol = 10)
y <- rowSums(x[, 1:5]) + rnorm(100)
fit <- glmGibbs(y, x, criterion = "BIC")
predict(fit, x[1:5, ])
}
