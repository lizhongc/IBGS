# IBGS 1.1.0

This release changes defaults and removes two arguments. Runs with the same seed give
different results from 1.0.0.

## Changes that can break existing code

* **`criterion` defaults to `"SIC"`** in every sampler, instead of `"AIC"` (see New
  features). Pass `criterion = "AIC"` for the old default.
* **`start` is removed.** Every chain starts from the empty model, the former default. The
  full-model start is ill-conditioned, and the criterion (notably AICc) can be degenerate
  there.
* **`fast` is removed** from `glmGibbs()` and `glmIBGS()`. Binomial and poisson additions
  are always scored by one warm-started IRLS step, the former `fast = TRUE`. Removals,
  additions to a model near separation (a fitted mu(1-mu), or mu, below 0.001) and
  accepted moves are fitted to convergence, so every recorded criterion is exact.
* **`max.size` defaults to `NULL`** in `glmGibbs()`, `coxGibbs()` and `lmeGibbs()`. This
  uses the size cap of abess, `round(n / (log(log(n)) * log(p)))`, held in `[2, p]`.
  Pass `max.size = ncol(x)` for no cap, the old default. `max.size` must be at least 2:
  with one predictor allowed, a single-flip chain cannot move between one-predictor
  models.
  - The fit records `max.size`, `prior.size` and `at.cap`. `prior.size` is the expected
    number of predictors under the independent Bernoulli prior implied by a criterion
    with a constant penalty per predictor (`NA` for AICc). `at.cap` is the share of
    recorded models at the cap.
  - A warning is given when the cap binds: `prior.size > max.size` and at least 10% of
    the recorded models are at the cap. The inclusion probabilities are then conditional
    on the cap.
* **`ebic.gamma` defaults to 1**, the value Chen & Chen (2012) show to be
  selection-consistent for any `p = O(n^kappa)`. The old value 0.5 qualifies only while
  `p < n`. A supplied value is held in `[max(0, 1 - log(n)/(2*log(p))), 1]`, with a
  message when it is changed. The Cox samplers use the number of events for `n`.
* **Model-averaged predictions on the response scale** (binomial, poisson):
  `predict(type = "response")` and `fitted()` average the models' fitted means,
  sum_i w_i g^{-1}(x b_i). Before, they applied the inverse link to the averaged linear
  predictor. That plug-in is biased when the models disagree: against exact enumeration
  (p = 12, near-separated logistic and poisson designs), its error did not fall with the
  run length (0.017 and 0.027 RMS, against 0.0005 and 0.004 for the new average).
  `type = "link"`, `coef(average = TRUE)` and the gaussian, lme and Cox predictions are
  unchanged.
* **`predict(newdata = NULL)`** stops with an error unless the default settings are used
  (`average = TRUE`, `weights = "ic"`, all retained models). The object stores only that
  average. Other settings used to return it silently.
* **The AICc penalty is `+Inf` when undefined** (npar >= n - 1).

## New features

* **`criterion = "SIC"`** in every sampler: the special information criterion of abess
  (Zhu et al., 2020, PNAS 117, 33117-33123), -2 logLik + m log(p) log(log(n)) for a model
  with m predictors. The Cox samplers use the number of events d for n. For the gaussian
  family it equals abess's criterion up to a constant, so the sampler targets the same
  optimum and adds inclusion probabilities and model averaging. Its penalty per
  predictor lies between those of BIC and exBIC.
* **Rao-Blackwellised estimates** from `glmGibbs()`, `coxGibbs()` and `lmeGibbs()`:
  - `marginal.prob.rb`: at every recorded visit to a predictor, the sampler adds its
    full conditional probability of inclusion, 1 / (1 + exp(-inv.temp * (IC_out - IC_in))),
    and averages over the visits. It has the same target as `marginal.prob`, at no extra
    cost. Against exact enumeration (p = 12-15, SIC), its root mean squared error was
    1.2-11 times smaller.
  - `model.prob.rb`, and `rb.unvisited`, the estimated probability of the models the
    chain never recorded.
  - `glmGibbs(rb.split = TRUE)` also returns `rb.unvisited.split` (Ghosh & Clyde, 2011).
    `rb.unvisited` is biased low, because it chooses the recorded models and estimates
    their probability from the same draws. The split version weights the models recorded
    in each half of the run by the masses from the other half. It refers to a run of half
    the length.
  - For binomial, poisson and Cox additions, the estimates use the one-step score. The
    mixed-model sampler fits every candidate exactly, so its estimates have no
    approximation error.
* **Model-averaging weights**: `coef()` and `predict()` take
  `weights = c("ic", "frequency", "rb")`. These are, in turn, criterion weights over the
  retained models (the default, as before), visit frequencies, and the Rao-Blackwellised
  model probabilities.
* **`n.models = Inf`** keeps every distinct recorded model, so `model.freq` is the full
  visit-frequency distribution.
* **`exact.chain = TRUE`** in `glmGibbs()` (binomial, poisson) and `coxGibbs()`: adds the
  second stage of delayed acceptance (Christen & Fox, 2005) to the one-step scoring. The
  chain's stationary distribution is then exactly proportional to exp(-inv.temp * IC).
  The default `FALSE` keeps the one-step sampler.
* **Separating fits are excluded** (binomial, poisson). A fit whose fitted means reach the
  numerical boundary (a probability within 1e-10 of 0 or 1, or a rate below 1e-10) has no
  maximum-likelihood estimate, so the sampler never moves there. Without this, at
  p >> n the best model under the size cap can be a separating model with a deviance
  near 0. A warning is given when the best model separates the data by `glm.fit()`'s
  own test, naming exBIC or a smaller `max.size` as the remedy.

## Bug fixes

* **IRLS no longer diverges silently.** A fit halves any Newton step that raises the
  deviance, and a fit that has not converged after the iteration limit fails. Before, a
  fit warm-started far from its optimum could oscillate, report success and record a
  criterion hundreds of units too large. The chain then froze at that model. One Newton
  step for a removal could also understate its fit by thousands of criterion units, which
  blocked every move near separation. A failed exact refit now rejects the move.
* **The Cox fit reaches the partial-likelihood maximum from large starting
  coefficients.** A full Newton step could overshoot; the linear predictor then hit the
  +-30 clamp and the fit stalled at a log-likelihood below the null model's. Those models
  got criteria thousands of units too large and were never accepted. The clamp is
  replaced by an exact shift of eta, and a step that lowers the log-likelihood is
  halved, as in `survival::coxph`. A regression test (`tests/test-coxfit.R`) checks this.
* **Summaries group the recorded draws by model**, not by criterion value, in every
  sampler. One model fitted from different warm starts could differ in the last digits.
  It was then listed several times in the top-model table, with its visit frequency
  split, and counted more than once in `coef()`, `predict()` and `fitted()`.
* **Important set when few candidates clear the threshold** (`glmIBGS()`, `coxIBGS()`,
  `lmeIBGS()`). When at most one candidate cleared `threshold`, 1.0.0 kept every
  candidate of the combined chain (20 or more) and forced them into every block fit of
  the next screen. Now, if none clears it, the most probable candidate is kept; otherwise
  exactly those that clear it are kept, as the method describes.
* **The final run of `coxIBGS()` and `lmeIBGS()` starts from the empty model.** It began
  from the full candidate set. Under heavy censoring that set can reach the event count,
  where AICc changes sign and a saturated model traps the chain.
* **Random-intercept variance ratio** (`lmeGibbs()`, `lmeIBGS()` with `group`). It was
  estimated by REML from the full model whenever `ncol(x) <= nrow(x) - 2`. When that
  design is rank-deficient, or its columns span the group indicators, the REML objective
  is flat and a value at the search boundary was returned (7000-90000 times the true
  ratio in a simulation with 20 group-level predictors and 10 groups). The design is now
  reduced to linearly independent columns, and the intercept-only model is used when the
  random intercept is not identifiable in it. Fits where the old estimate was well
  defined are unchanged.
* **The collinearity test is scale-free.** A pivot is rejected when its square is below
  1e-10 times its diagonal entry. Before, an absolute threshold dropped predictors
  measured on a small scale.
* **The exBIC documentation cites Chen & Chen (2012)**, *Extended BIC for small-n-large-P
  sparse GLM*, whose `2 nu(s) gamma log P` form is the one implemented.

## Performance

* **Sweep bookkeeping.** A single-coordinate flip splices the coordinate into the sorted
  list of active columns, instead of rescanning all `p` candidates.
* **Batched scoring of additions.** The gaussian sampler scores every candidate addition
  with one triangular solve (BLAS-3 `dtrsm`) per sweep. The binomial and poisson samplers
  compute the first Newton step's weights once per accepted move and batch the
  candidates' normal equations the same way. A batch is used only where it pays and is
  well conditioned; removals and the Cox sampler keep the direct fit.
* **The gaussian Gram matrix is cached by row**, in a pool of at most 512 MB, instead of
  forming all (p+1)^2 entries up front. Peak memory at p = 20000 fell from 3.1 GB to
  0.6 GB, with identical results.
* **Cox samplers.**
  - Each chain caches the criterion of every model it fits. Under exBIC, 95-99% of fits
    were repeats.
  - Without tied event times, a Newton pass is an O(n q) risk-set sweep plus two `dsyrk`
    updates, instead of an O(n q^2) sweep.
  - Additions are scored by one Newton step, as in `glmGibbs()`, with the exact Efron
    partial likelihood at the stepped coefficients.
  - Together, `coxIBGS()` with exBIC on n = 300, p = 1000 ran on one core in 1.9 s
    instead of 391 s, with the same selected predictors. One-step scoring then made
    `coxGibbs()` a further 1.6-7 times faster (n = 200-500, p = 50-1000).

# IBGS 1.0.0

Initial CRAN release.

## Variable selection

* Iterated block Gibbs samplers with screen–select–threshold refinement
  (`glmIBGS()`, `coxIBGS()`, `lmeIBGS()`) and matching plain block Gibbs samplers
  (`glmGibbs()`, `coxGibbs()`, `lmeGibbs()`) for ultrahigh-dimensional problems.
* Families: gaussian, binomial and poisson generalized linear models (least
  squares / iteratively reweighted least squares), the Cox proportional-hazards
  model (Efron partial likelihood), and linear mixed models.
* Model selection by `AIC`, `BIC`, `AICc` or extended BIC (`exBIC`).

## Sampler controls

* `start = c("null", "full")` sets the initial model of the Gibbs chain(s); the
  default `"null"` starts from the empty model and grows, avoiding the
  ill-conditioned full-model start.
* `permute = TRUE` (the default) draws a fresh random coordinate permutation
  (Fisher–Yates) each Gibbs sweep, so every coordinate is updated exactly once per
  sweep; `permute = FALSE` restores a fixed in-order sweep.
* `glmGibbs()`/`glmIBGS()` accept an opt-in `fast = TRUE` for the binomial/poisson
  families, scoring each single-coordinate proposal with one warm-started IRLS step
  and re-fitting only accepted models to full convergence (reported criteria and
  coefficients stay exact).
* Parallel block screening through 'OpenMP' (`n.cores`) and an optional
  near-collinearity guard (`cor.check`).

## Model averaging

* Each fit retains the best `n.models` models, summarized in C so the returned
  object stays compact even for thousands of predictors.
* `predict()`, `fitted()` and `coef()` average over the retained models with
  smooth-SIC (BMA-style) weights, on the link or response scale; a single retained
  model can be selected with `average = FALSE`. Conditional prediction with
  random-effect BLUPs is available for `lme` fits.

## Object methods and diagnostics

* `print()` and `summary()` for the fit, with selected-variable and top-model
  tables and a convergence-diagnostics block.
* `plot()` dispatches to the diagnostics, also exported individually:
  `plotICtrace()` (criterion trace), `plotMargProb()` (marginal inclusion
  probabilities as a dot-and-whisker plot), `plotModelFreq()` (top-model visit
  frequencies), `plotGelman()` and `plotAutocorr()`. `plotMargProb()` and
  `plotModelFreq()` accept `horizontal = TRUE` for a horizontal layout.
* Convergence diagnostics computed in C: the Gelman–Rubin shrink-factor evolution,
  the Geweke z-statistic, the effective sample size, and the autocorrelation of the
  criterion trace.

## C backend

* The sampler is implemented in C with parallel block screening through 'OpenMP'.
