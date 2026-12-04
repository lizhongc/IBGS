# The restricted Gibbs sampler for the Cox model
#
# The standalone (non-block) Metropolis-within-Gibbs sampler for the Cox
# proportional-hazards model that searches the model space directly over all
# predictors, with the model size capped at max.size.  This is the
# survival-analysis counterpart of glmGibbs(): every candidate
# Cox model is fitted by its Efron partial likelihood in a fast C routine
# (cox_gibbs_glm), and the summary is assembled by refitting the top
# models in C.  Intended for problems where the full design is
# manageable; use coxIBGS() in ultrahigh dimensions.
#
# The chain starts from the empty model (no covariates; the Cox model has no
# intercept) and grows, which avoids the ill-conditioned saturated start where the
# criterion (notably AICc) can be degenerate.
#
# Arguments:
#   y          the event/censoring time (a non-negative numeric vector)
#   status     the event indicator: 1 = event (death), 0 = censored
#   x          the predictors
#   max.size   the maximal number of predictors in a candidate model;
#              default NULL: the abess cap round(n / (log(log n) log p)) held in
#              [2, p]; ncol(x) gives no cap
#   permute    the coordinate visiting order within each Gibbs sweep. TRUE
#              draws a fresh random permutation each sweep, so every
#              predictor is updated exactly once per sweep (without
#              replacement); FALSE uses a fixed in-order systematic sweep. TRUE is the default.
#   n.models   the number of top selected models, default is 10
#   threshold  the threshold to select the important predictors, default 0.9
#   n.draws    the half number of generated samples, default is 1000
#   inv.temp the tuning parameter, default is 0.5
#   ebic.gamma the parameter for extended BIC, default is 1.  Held at the
#              consistency floor: a value below max(0, 1 - log(d)/(2*log(p))) is
#              raised to it and a value above 1 is lowered (Chen & Chen, 2012).
#              d is the number of events, the effective sample size the Cox
#              criterion penalises with
#   criterion  the model selection criterion: SIC (the default), AIC, BIC, AICc or exBIC
#              (abess's criterion, -2logPL + m log(p) log(log(d)), d the number
#              of events)
#   weights    optional prior case weights (length nrow(x)); defaults
#              to all ones
#   exact.chain if TRUE, add the second stage of delayed acceptance, so the chain
#              targets exp(-inv.temp * IC) exactly although additions are scored by
#              one Newton step; the Rao-Blackwellised estimates keep the one-step
#              score.  Default FALSE
#   cor.check optional correlation threshold; NULL (default) skips the
#            check.  A scalar such as 0.9999 runs an O(p^2) scan of the predictors
#            and stops if any pair has absolute correlation above it (naming the
#            offenders), since near-duplicate columns destabilise the fits.
#
# Value: an object of class "IBGS" summarising the search, with
#   components marginal.prob (the marginal inclusion probability of each
#   predictor), selected.vars (the names of the predictors above the
#   threshold), var.names, coef (the coefficient matrix of the top
#   n.models models), model.ic and model.freq (the criterion
#   and visit frequency of each top model), marginal.prob.rb (the
#   Rao-Blackwellised inclusion probabilities), model.prob.rb and rb.unvisited
#   (Rao-Blackwellised probabilities of the top models and of the never-recorded
#   models), ic.trace (the criterion at every generation) and criterion (the
#   criterion name).  Has
#   print, summary, coef and plot methods.
coxGibbs <- function(y, status, x, max.size = NULL, permute = TRUE,
                            n.models = 10, threshold = 0.9, n.draws = 1000,
                            inv.temp = 0.5, ebic.gamma = 1,
                            criterion = c("SIC", "AIC", "BIC", "AICc", "exBIC"),
                            weights = NULL, cor.check = NULL, exact.chain = FALSE){
  criterion <- match.arg(criterion)
  info.code <- match(criterion, c("AIC", "BIC", "AICc", "exBIC", "SIC")) - 1L

  x <- as.matrix(x)
  p <- ncol(x)
  var.names <- colnames(x)
  if (is.null(var.names)) var.names <- paste0("V", seq_len(p))
  if (is.null(max.size)) max.size <- .ibgs.cap(nrow(x), p)

  if (length(status) != nrow(x)) stop("'status' must have length nrow(x)")
  if (is.null(weights)) weights <- rep(1, nrow(x))

  # optional fail-fast on near-duplicate covariates (cor.check = NULL skips it)
  if (!is.null(cor.check)) .check.high.cor(x, var.names, cor.check)

  # exBIC is selection-consistent only above the Chen & Chen (2012) gamma floor;
  # the Cox penalty uses the event count as its effective sample size
  ebic.gamma <- .ebic.gamma.floor(ebic.gamma, criterion, sum(status != 0), p)

  # n.models = Inf keeps every distinct recorded model (at most n.draws of them)
  if (is.infinite(n.models)) n.models <- n.draws

  # single, serial (non-block) Metropolis-within-Gibbs run over all p predictors
  out <- .Call("cox_gibbs_glm",
               y, status, x, weights, max.size, permute, n.draws, inv.temp,
               ebic.gamma, info.code, n.models, as.logical(exact.chain),
               PACKAGE = "IBGS")

  result <- .ibgs.object(out, inv.temp, criterion, "cox", FALSE)
  result$marginal.prob     <- out$v.prob
  result$marginal.prob.rb  <- out$v.prob.rb
  result$model.prob.rb     <- out$model.prob.rb
  result$rb.unvisited      <- out$rb.unvisited
  result$selected.vars     <- var.names[out$v.prob > threshold]
  result$threshold         <- threshold
  result$var.names         <- var.names
  result$linear.predictors <- .ibgs.lp(result, x)
  result <- .ibgs.cap.check(result, out$size.trace, max.size,
                            .ibgs.prior.size(criterion, sum(status != 0), p, ebic.gamma))
  return(result)
}
