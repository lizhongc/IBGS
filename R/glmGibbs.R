# The restricted Gibbs sampler (linear model)
#
# The standalone (non-block) Metropolis-within-Gibbs sampler that searches the
# model space directly over all predictors, with the model size capped at
# max.size.  Every candidate linear model is fitted by ordinary least
# squares in a fast C routine (gibbs_sampler_gaussian); the summary is
# assembled by refitting the top models in C to recover their coefficients.
# Unlike
# glmIBGS(), this sampler does not split the predictors
# into blocks and is intended for problems where the full design is manageable.
#
# The chain starts from the empty model (intercept only) and grows, which avoids
# the ill-conditioned saturated start where the criterion (notably AICc) can be
# degenerate.  For the binomial and poisson families each single-coordinate
# proposal is scored with one warm-started IRLS step and only accepted models are
# re-fitted to convergence, so the recorded criteria stay exact while the
# accept/reject decision uses the cheap approximate score.
#
# Arguments:
#   y        the response variable
#   x        the predictors
#   max.size the maximal number of predictors in a candidate model; must be at
#            least 2.  NULL (default) uses the abess cap round(n / (log(log n)
#            log p)) held in [2, p]; ncol(x) gives no cap
#   permute  the coordinate visiting order within each Gibbs sweep. TRUE
#            draws a fresh random permutation each sweep, so every
#            predictor is updated exactly once per sweep (without replacement);
#            FALSE uses a fixed in-order systematic sweep. TRUE is the default.
#   n.models the number of top selected models, default is 10
#   threshold the threshold to select the important predictors, default 0.9
#   n.draws  the half number of generated samples, default is 1000
#   inv.temp the tuning parameter, default is 0.5
#   ebic.gamma the parameter for extended BIC, default is 1.  Held at the
#            consistency floor: a value below max(0, 1 - log(n)/(2*log(p))) is
#            raised to it and a value above 1 is lowered (Chen & Chen, 2012)
#   criterion the selected model selection criterion from AIC, AICc, BIC, exBIC and
#            SIC (abess's criterion, -2logLik + m log(p) log(log(n)))
#   family   the model family: "gaussian", "binomial" or "poisson"
#   weights  optional prior weights (length nrow(x)); as in
#            glm().  For the binomial family y may be a fraction
#            (proportion of successes) with weights the number of trials.
#            Defaults to all ones.
#   cor.check optional correlation threshold; NULL (default) skips the
#            check.  A scalar such as 0.9999 runs an O(p^2) scan of the predictors
#            and stops if any pair has absolute correlation above it (naming the
#            offenders), since near-duplicate columns destabilise the fits.
#   rb.split also return rb.unvisited.split, the RB-split estimate of the
#            probability of never-recorded models (Ghosh & Clyde, 2011): the
#            models recorded in one half of the run are weighted by the
#            Rao-Blackwell masses of the other half.  Default FALSE.
#   exact.chain binomial/poisson: add the second stage of delayed acceptance
#            (Christen & Fox, 2005) to the one-step scoring of additions, so the
#            chain targets exp(-k IC) exactly.  The RB estimates still use the
#            one-step score.  Ignored for gaussian.  Default FALSE.
#
# Value: an object of class "IBGS" summarising the search, with
#   components marginal.prob (the marginal inclusion probability of each
#   predictor), selected.vars (the names of the predictors above the
#   threshold), var.names, coef (the coefficient matrix of the top
#   n.models models), model.ic and model.freq (the criterion
#   and visit frequency of each top model), ic.trace (the criterion at
#   every generation) and criterion (the criterion name).  Has
#   print, summary, coef and plot methods.
glmGibbs <- function(y, x, max.size = NULL, permute = TRUE, n.models = 10,
                         threshold = 0.9, n.draws = 1000, inv.temp = 0.5,
                         ebic.gamma = 1,
                         criterion = c("SIC", "AIC", "BIC", "AICc", "exBIC"),
                         family = c("gaussian", "binomial", "poisson"),
                         weights = NULL, cor.check = NULL, rb.split = FALSE,
                         exact.chain = FALSE){
  criterion <- match.arg(criterion)
  family    <- match.arg(family)
  # 0-based integer codes for the C layer
  info.code   <- match(criterion, c("AIC", "BIC", "AICc", "exBIC", "SIC")) - 1L
  family.code <- match(family, c("gaussian", "binomial", "poisson")) - 1L

  x <- as.matrix(x)
  p <- ncol(x)
  var.names <- colnames(x)
  if (is.null(var.names)) var.names <- paste0("V", seq_len(p))
  if (is.null(max.size)) max.size <- .ibgs.cap(nrow(x), p)

  # a single-flip chain needs room for two predictors: with max.size = 1 it can
  # neither drop (empty model excluded) nor add, and stays on its first model
  if (max.size < 2)
    stop("'max.size' must be at least 2 (and x must have at least 2 columns): ",
         "with max.size = 1 the sampler cannot move between one-predictor models")

  if (is.null(weights)) weights <- rep(1, nrow(x))

  # optional fail-fast on near-duplicate covariates (cor.check = NULL skips it)
  if (!is.null(cor.check)) .check.high.cor(x, var.names, cor.check)

  # exBIC is selection-consistent only above the Chen & Chen (2012) gamma floor
  ebic.gamma <- .ebic.gamma.floor(ebic.gamma, criterion, nrow(x), p)

  # n.models = Inf keeps every distinct recorded model (at most n.draws of them)
  if (is.infinite(n.models)) n.models <- n.draws

  # single, serial (non-block) Metropolis-within-Gibbs run over all p predictors
  out <- .Call("gibbs_sampler_glm",
               y, x, weights, max.size, permute, n.draws,
               inv.temp, ebic.gamma, info.code, family.code, n.models,
               as.logical(rb.split), as.logical(exact.chain), PACKAGE = "IBGS")

  result <- .ibgs.object(out, inv.temp, criterion, family, TRUE)
  result$marginal.prob     <- out$v.prob
  result$marginal.prob.rb  <- out$v.prob.rb
  result$model.prob.rb     <- out$model.prob.rb
  result$rb.unvisited      <- out$rb.unvisited
  if (rb.split) result$rb.unvisited.split <- out$rb.unvisited.split
  result$selected.vars     <- var.names[out$v.prob > threshold]
  result$threshold         <- threshold
  result$var.names         <- var.names
  result$linear.predictors <- .ibgs.lp(result, x)
  if (family %in% c("binomial", "poisson"))      # response-scale averaged means
    result$fitted.values <- .ibgs.mu(result, x)
  .check.separation(result, x)   # warns if the best model separates the data
  result <- .ibgs.cap.check(result, out$size.trace, max.size,
                            .ibgs.prior.size(criterion, nrow(x), p, ebic.gamma))
  return(result)
}
