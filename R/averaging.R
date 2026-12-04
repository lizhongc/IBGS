# Model averaging for the "IBGS" result object.
#
# Each sampler retains the best n.models models -- their coefficient columns,
# criterion values and visit frequencies -- assembled into the "IBGS" object by
# .ibgs.object() (methods.R).  This file turns that retained set into estimates
# and predictions: the smooth-SIC weighting (.ibgs.weights), the averaged
# link-scale linear predictor (.ibgs.lp) and the family inverse link
# (.ibgs.response), and the user-facing S3 methods coef(), predict() and
# fitted().  All three model-average by default (BMA-style over the top models)
# but can also report a single retained model.

# Model-averaging weights over the best n.models retained models, normalised to
# sum to one over them.  Shared by coef.IBGS(), predict.IBGS() and fitted.IBGS().
#   "ic"        w_i proportional to exp(-inv.temp * (IC_i - min IC)): the target
#               probabilities renormalised over the retained models (the default)
#   "frequency" w_i proportional to the visit frequency (model.freq); with all
#               visited models retained (n.models = Inf) this is the ergodic
#               average over the recorded sweeps
#   "rb"        w_i proportional to the Rao-Blackwellised model probability
#               (model.prob.rb; fits of glmGibbs, coxGibbs and lmeGibbs)
.ibgs.weights <- function(object, n.models = object$n.models,
                          weights = c("ic", "frequency", "rb")) {
  weights  <- match.arg(weights)
  n.models <- min(n.models, object$n.models)
  i <- seq_len(n.models)
  w <- switch(weights,
    ic        = { sic <- object$model.ic[i]; exp(-object$inv.temp * (sic - min(sic))) },
    frequency = object$model.freq[i],
    rb        = {
      if (is.null(object$model.prob.rb) || anyNA(object$model.prob.rb))
        stop("Rao-Blackwellised model probabilities are not available for this fit")
      object$model.prob.rb[i]
    })
  w / sum(w)
}

# Link-scale linear predictor of a design x under the averaged model (BMA over the
# top n.models, the default) or a single retained model (average = FALSE).  x has
# the original predictor columns; an intercept column is prepended for the
# families that carry one.  Linear averaging collapses the top models' coefficient
# columns into one averaged vector, so this is a single matrix-vector product.
.ibgs.lp <- function(object, x, n.models = object$n.models, average = TRUE,
                     model = 1, weights = "ic") {
  x <- as.matrix(x)
  if (isTRUE(average)) {
    w  <- .ibgs.weights(object, n.models, weights)
    bw <- object$coef[, seq_len(length(w)), drop = FALSE] %*% w
  } else {
    bw <- object$coef[, model]
  }
  Xd <- if (isTRUE(object$has.intercept)) cbind(1, x) else x
  as.numeric(Xd %*% bw)
}

# Apply the family inverse link to a linear predictor.  type = "link" returns it
# unchanged; "response" maps to the response scale (identity for gaussian/lme,
# logistic for binomial, exponential for poisson and for the cox relative-risk
# score exp(x beta)).
# Model-averaged mean on the response scale, sum_i w_i g^{-1}(x b_i), for the
# binomial and poisson families: the model-averaging (BMA) predictive mean.  It
# differs from g^{-1} of the averaged linear predictor (the averaged-coefficient
# plug-in, .ibgs.lp) because the inverse link is nonlinear.  One column of means
# per retained model, then a matrix-vector product with the weights.
.ibgs.mu <- function(object, x, n.models = object$n.models, weights = "ic") {
  w  <- .ibgs.weights(object, n.models, weights)
  Xd <- if (isTRUE(object$has.intercept)) cbind(1, as.matrix(x)) else as.matrix(x)
  lp <- Xd %*% object$coef[, seq_len(length(w)), drop = FALSE]
  as.numeric(.ibgs.response(lp, object$family, "response") %*% w)
}

.ibgs.response <- function(lp, family, type) {
  if (type == "link") return(lp)
  switch(family,
         gaussian = lp,
         binomial = 1 / (1 + exp(-lp)),
         poisson  = exp(lp),
         cox      = exp(lp),
         lme      = lp,
         lp)
}

# Coefficients of an IBGS fit
#
# Returns the coefficient vector of one of the retained top models, or the
# model-averaged coefficient vector (smooth-SIC weights over the best
# n.models, the same weighting predict()/fitted() use).  The
# vector is named by the predictors (with "(Intercept)" first for the
# families that carry an intercept).
#
# Arguments:
#   object   an "IBGS" result
#   model    which retained model (1 = best by criterion), used when
#            average = FALSE
#   average  average over the top n.models instead of a single model
#   n.models number of top models to average when average = TRUE
#   weights  model weights: "ic" (default), "frequency" or "rb" (.ibgs.weights)
#   ...      ignored
# Value: a named numeric vector of coefficients
coef.IBGS <- function(object, model = 1, average = FALSE,
                      n.models = object$n.models,
                      weights = c("ic", "frequency", "rb"), ...) {
  weights <- match.arg(weights)
  nm <- if (isTRUE(object$has.intercept)) c("(Intercept)", object$var.names)
        else object$var.names
  if (isTRUE(average)) {
    w <- .ibgs.weights(object, n.models, weights)
    b <- as.numeric(object$coef[, seq_len(length(w)), drop = FALSE] %*% w)
  } else {
    b <- object$coef[, model]
  }
  stats::setNames(as.numeric(b), nm)
}

# Predict method for an IBGS fit
#
# Model-averaged prediction (the default) or single-model prediction on new data,
# on the response (default) or link scale.  For binomial / poisson the averaged
# response is the average of the models' means (.ibgs.mu), not g^{-1} of the
# averaged linear predictor.  With newdata = NULL the stored default
# model average of the training data (average = TRUE, weights "ic", all retained
# models; see fitted.IBGS) is returned, and other settings stop with an error.  For an lme fit, supplying group.new or Z.new adds the matching
# model-averaged random-effect BLUP (conditional prediction); unseen groups
# contribute 0 (the marginal mean).
#
# Arguments:
#   object    an "IBGS" result
#   newdata   new predictor data (matrix/data frame with the original columns);
#             NULL returns the training fitted values
#   type      "response" (default) or "link"
#   average   average over the top n.models (default) instead of one model
#   n.models  number of top models to average when average = TRUE
#   model     which retained model to use when average = FALSE (1 = best)
#   weights   model weights: "ic" (default), "frequency" or "rb" (.ibgs.weights)
#   group.new lme: grouping factor of the new data for conditional prediction
#   Z.new     lme: random-effects design of the new data for conditional prediction
#   ...       ignored
# Value: a numeric vector of predictions
predict.IBGS <- function(object, newdata = NULL, type = c("response", "link"),
                         average = TRUE, n.models = object$n.models, model = 1,
                         weights = c("ic", "frequency", "rb"),
                         group.new = NULL, Z.new = NULL, ...) {
  type <- match.arg(type)
  weights <- match.arg(weights)
  fam  <- if (is.null(object$family)) "gaussian" else object$family
  # binomial / poisson averaged means are averaged on the response scale
  resp.avg <- type == "response" && isTRUE(average) && fam %in% c("binomial", "poisson")
  if (resp.avg && !is.null(newdata))
    return(.ibgs.mu(object, newdata, n.models, weights))
  if (is.null(newdata)) {
    # the object stores only the default average (weights "ic" over all retained
    # models) on the training data; anything else needs the predictors
    if (!isTRUE(average) || weights != "ic" || n.models < object$n.models)
      stop("with newdata = NULL only the default model average (average = TRUE, ",
           "weights = \"ic\", all retained models) is stored; supply newdata ",
           "(the training predictors) for other settings")
    if (resp.avg && !is.null(object$fitted.values)) return(object$fitted.values)
    lp <- object$linear.predictors            # stored averaged training lp (link)
  } else {
    lp <- .ibgs.lp(object, newdata, n.models, average, model, weights)
    # lme conditional prediction: add the model-averaged random-effect BLUP
    if (fam == "lme" && !is.null(object$re) &&
        (!is.null(group.new) || !is.null(Z.new))) {
      w    <- .ibgs.weights(object, n.models, weights)
      blup <- object$re$blup[, seq_len(length(w)), drop = FALSE] %*% w
      if (object$re$type == "group" && !is.null(group.new)) {
        idx <- match(as.character(group.new), object$re$levels)
        lp  <- lp + ifelse(is.na(idx), 0, blup[idx])
      } else if (!is.null(Z.new)) {
        lp <- lp + as.matrix(Z.new) %*% blup
      }
    }
  }
  .ibgs.response(lp, fam, type)
}

# Fitted values of an IBGS fit
#
# The model-averaged fitted values on the training data, on the response (default)
# or link scale.  The averaged training linear predictor is computed once at fit
# time and stored on the object, so this is cheap even in high dimensions.
#
# Arguments:
#   object an "IBGS" result
#   type   "response" (default) or "link"
#   ...    ignored
# Value: a numeric vector of fitted values
fitted.IBGS <- function(object, type = c("response", "link"), ...) {
  type <- match.arg(type)
  fam  <- if (is.null(object$family)) "gaussian" else object$family
  if (type == "response" && !is.null(object$fitted.values)) return(object$fitted.values)
  .ibgs.response(object$linear.predictors, fam, type)
}
