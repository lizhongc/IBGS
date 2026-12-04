# The iterated block Gibbs sampler for the linear mixed model (fixed-effect part)
#
# Fixed-effect variable selection for a linear mixed model in ultrahigh
# dimensions, holding the random part fixed.  This is the mixed-model
# counterpart of glmIBGS(): the whole search (refinement iterations,
# random block screening and the final long run) runs in a single multicore C
# routine on the whitened data.  With the random structure held the marginal
# model is y ~ N(X beta, V) with V fixed; whitening by
# V = L Lt reduces each candidate fit to ordinary least squares.  The
# variance component(s) are estimated once (random-intercept case, by REML from
# the largest estimable fixed model) or supplied, and held fixed.
#
# Every chain -- the per-block screening runs, the combined select run and the
# final long run -- starts from the empty model (intercept only) and grows, which
# avoids the ill-conditioned saturated start where the criterion (notably AICc) can
# be degenerate.
#
# Specify the random part with exactly one of: group (a grouping factor
# for a random intercept), Z + varcomp, or a marginal covariance
# V.
#
# Arguments:
#   y          the response variable
#   x          the fixed-effect predictors
#   group      a grouping factor (length nrow(x)) for a random
#              intercept
#   Z          a random-effects design matrix (general random part)
#   varcomp    a list list(sigma2b, sigma2e) of variance components
#              used with Z
#   V          the marginal covariance V (n x n), supplied directly
#   n.refine   the number of refinement iterations, default is 3
#   n.models   the number of top selected models, default is 10
#   block.size the number of predictors in small groups, default is 30
#   n.keep     the number of selected predictors in the first step, default 20
#   threshold  the threshold to select the important predictors, default 0.9
#   permute    the coordinate visiting order within each Gibbs sweep. TRUE
#              draws a fresh random permutation each sweep, so every
#              predictor is updated exactly once per sweep (without
#              replacement); FALSE uses a fixed in-order systematic sweep. TRUE is the default.
#   n.draws    the half number of generated samples, default is 250
#   inv.temp the tuning parameter, default is 0.5
#   ebic.gamma the parameter for extended BIC, default is 1.  Held at the
#              consistency floor: a value below max(0, 1 - log(n)/(2*log(p))) is
#              raised to it and a value above 1 is lowered (Chen & Chen, 2012)
#   criterion  the model selection criterion: SIC (the default), AIC, BIC, AICc or exBIC
#   n.cores    the number of OpenMP threads for the block screening
#              (0 = use all available cores), default is 1 (serial)
#   cor.check optional correlation threshold; NULL (default) skips the
#            check.  A scalar such as 0.9999 stops if any pair of predictors has
#            absolute correlation above it.
#
# Value: an object of class "IBGS" summarising the search, with
#   components marginal.prob (the marginal inclusion probability of each
#   predictor), selected.vars (the names of the predictors above the
#   threshold), var.names, coef (the coefficient matrix of the top
#   n.models models), model.ic and model.freq (the criterion
#   and visit frequency of each top model), ic.trace (the criterion at
#   every generation), criterion (the criterion name) and, when the random part
#   is given via group or Z + varcomp, re (the random-effect BLUPs used for
#   conditional prediction; a directly supplied V gives the fit without re).
#   Has print, summary, coef and plot methods.
lmeIBGS <- function(y, x, group = NULL, Z = NULL, varcomp = NULL, V = NULL,
                    n.refine = 3, n.models = 10, block.size = 30, n.keep = 20,
                    threshold = 0.9, permute = TRUE, n.draws = 250,
                    inv.temp = 0.5, ebic.gamma = 1,
                    criterion = c("SIC", "AIC", "BIC", "AICc", "exBIC"), n.cores = 1L,
                    cor.check = NULL){
  criterion <- match.arg(criterion)
  info.code <- match(criterion, c("AIC", "BIC", "AICc", "exBIC", "SIC")) - 1L

  x <- as.matrix(x)
  p <- ncol(x)
  var.names <- colnames(x)
  if (is.null(var.names)) var.names <- paste0("V", seq_len(p))
  storage.mode(x) <- "double"

  if (!is.null(cor.check)) .check.high.cor(x, var.names, cor.check)

  # whiten by the held marginal covariance (estimating variance components once)
  wh <- .lme.whiten(y, x, group, Z, varcomp, V)

  # exBIC is selection-consistent only above the Chen & Chen (2012) gamma floor
  ebic.gamma <- .ebic.gamma.floor(ebic.gamma, criterion, nrow(x), p)

  out <- .Call("lme_ibgs_glm",
               wh$ystar, wh$xstar, wh$istar,
               n.refine, block.size, n.keep, threshold, permute, n.draws,
               inv.temp, ebic.gamma, info.code, wh$logdetV0, n.cores, n.models,
               PACKAGE = "IBGS")

  .lme.result(out, y, x, var.names, wh, inv.temp, criterion, threshold)
}
