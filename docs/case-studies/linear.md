Case study: sparse linear regression with glmGibbs
================

This case study runs the standard IBGS pipeline on a simulated linear
regression with 2000 predictors and 300 observations. The truth is
known, so every step can be checked against it. The pipeline has five
steps:

1.  fit the block Gibbs sampler `glmGibbs`;
2.  check its convergence;
3.  check the size cap;
4.  read the inclusion probabilities;
5.  predict by model averaging.

A last section shows how the choice of criterion changes the selection.

## Simulate a sparse linear model with correlated predictors

The predictors are standard normal with AR(1) correlation 0.5 between
neighbouring columns. Six of them have an effect, ranging from strong to
weak:

``` r
library(IBGS)
source("_common.R")

set.seed(2026)
n <- 300; p <- 2000; sigma <- 1.5
truth  <- sprintf("X%04d", c(10, 388, 766, 1144, 1522, 1900))
effect <- c(1.5, -1.2, 1.0, -0.8, 0.6, -0.5)

x <- ar1_design(n, p, rho = 0.5)
colnames(x) <- sprintf("X%04d", seq_len(p))
y <- drop(x[, truth] %*% effect) + rnorm(n, sd = sigma)

x.test <- ar1_design(1000, p, rho = 0.5)
colnames(x.test) <- colnames(x)
mu.test <- drop(x.test[, truth] %*% effect)
```

The test set of 1000 observations comes from the same model. Predictions
are compared with its true mean `mu.test`, so the prediction error
contains no noise.

## glmGibbs samples models under the SIC criterion

The `glmGibbs` function runs a Metropolis-within-Gibbs sampler over the
inclusion indicators of all 2000 predictors. Each sweep visits every
predictor once, in random order, and proposes to add or drop it. A
proposal that lowers the criterion is always accepted, and one that
raises it is accepted with a probability that decays with the increase.

The default criterion is the special information criterion of abess
(SIC), -2 log L + m log(p) log(log(n)) for a model with m predictors.
Its penalty per predictor grows with p, which keeps noise predictors out
when p is large.

``` r
time.fit <- system.time(fit <- glmGibbs(y, x))[["elapsed"]]
fit
```

    #> Iterated Block Gibbs Sampler (IBGS)
    #> -----------------------------------
    #> Family:     gaussian
    #> Criterion:  SIC
    #> Predictors: 2000   |   Selected (marginal prob > 0.9): 6
    #>   X0010, X0388, X0766, X1144, X1522, X1900
    #> Best model: SIC = 1174,  size = 7,  visit freq = 0.001
    #> Models retained: 10
    #> 
    #> Use summary() for the variable/model tables and plot() for diagnostics.

The 1000 recorded sweeps took 9.6 seconds.

## The convergence diagnostics show a stable chain

The `summary` function adds the selected-variable table, the top models
and the convergence diagnostics:

``` r
summary(fit)
```

    #> IBGS fit: family = gaussian, criterion = SIC, predictors = 2000
    #> 
    #> Selected variables (marginal prob > 0.9):
    #>  variable marginal.prob best.coef
    #>     X0010         1.000     1.431
    #>     X0388         1.000    -1.223
    #>     X0766         1.000      1.09
    #>     X1144         1.000   -0.7617
    #>     X1522         1.000    0.4833
    #>     X1900         1.000   -0.5609
    #> 
    #> Top 10 models (by SIC):
    #>  rank        ic  freq size
    #>     1 1174.3133 0.001    7
    #>     2 1177.3150 0.001    7
    #>     3 1178.5100 0.001    8
    #>     4 1179.0474 0.001    8
    #>     5 1182.1375 0.001    8
    #>     6 1183.2833 0.001    7
    #>     7 1186.1130 0.001    9
    #>     8 1186.1451 0.001    7
    #>     9 1186.2626 0.001    7
    #>    10 1187.1551 0.001    8
    #> 
    #> Convergence diagnostics (on the SIC trace):
    #>   Gelman-Rubin R-hat: 1.001 (upper 1.006)
    #>   Geweke z:           0.830
    #>   Effective size:     882.5
    #>   Autocorrelation lag 1: 0.062

The diagnostics are computed on the trace of the criterion. As rules of
thumb, the chain has mixed when:

- the Gelman-Rubin R-hat is below 1.1;
- the Geweke z-statistic lies within ±2;
- the effective sample size is in the hundreds.

Here R-hat is 1.001, the Geweke z is 0.83 and the effective sample size
is 883. The criterion trace and the R-hat evolution show the same:

``` r
par(mfrow = c(1, 2))
plot(fit, which = "ictrace")
plot(fit, which = "gelman")
```

![](figures/linear-trace-1.png)<!-- -->

The trace moves within a band without trend, and R-hat settles near 1
early in the run.

## The size cap does not bind

The sampler never visits a model with more than `max.size` predictors.
The default cap is that of abess, round(n / (log(log(n)) log(p))), which
is 23 here. The fit reports three numbers to check against it:

``` r
c(max.size = fit$max.size, prior.size = fit$prior.size, at.cap = fit$at.cap)
```

    #>   max.size prior.size     at.cap 
    #>   23.00000   45.27779    0.00300

- `prior.size` is the number of predictors that the criterion’s penalty
  alone would favour: SIC behaves like an independent prior on each
  predictor that expects 45.3 of them.
- `at.cap` is the share of recorded models at the cap.

Here `at.cap` is 0.003, so the data hold the models well below the cap
and the results are not conditional on it. When `prior.size` exceeds the
cap and at least 10% of the models sit at the cap, `glmGibbs` gives a
warning. The inclusion probabilities are then conditional on the cap
(see the last section).

## The inclusion probabilities recover the true predictors

The marginal inclusion probability of a predictor is the share of sweeps
in which it is in the model (`marginal.prob`). The Rao-Blackwellised
version (`marginal.prob.rb`) averages, at every visit, the probability
that the predictor is in the model given all the others. Both estimate
the same quantity, but the second has a smaller Monte Carlo error.
Predictors above `threshold` (0.9 by default) are selected:

``` r
plot(fit, which = "margprob")
```

![](figures/linear-margprob-1.png)<!-- -->

The table lists every true or selected predictor:

``` r
recovery_table(truth, effect, list(SIC = fit))
```

    #>   variable true.effect  SIC
    #> 1    X0010         1.5 TRUE
    #> 2    X0388        -1.2 TRUE
    #> 3    X0766         1.0 TRUE
    #> 4    X1144        -0.8 TRUE
    #> 5    X1522         0.6 TRUE
    #> 6    X1900        -0.5 TRUE

``` r
probs <- cbind(visits = fit$marginal.prob, rb = fit$marginal.prob.rb)
rownames(probs) <- fit$var.names
round(probs[truth, ], 3)
```

    #>       visits rb
    #> X0010      1  1
    #> X0388      1  1
    #> X0766      1  1
    #> X1144      1  1
    #> X1522      1  1
    #> X1900      1  1

SIC selects 6 of the 6 true predictors, with 0 false positives. The
largest inclusion probability of any noise predictor is 0.28, so there
is a clear gap between the true predictors and the rest. Even the
weakest effect, -0.5, is detected with 300 observations.

## The posterior is spread over many models

The inclusion probabilities are clear, but no single model dominates.
The best model was visited in 0.1% of the sweeps. The estimated
probability of the models the chain never recorded is high:
`rb.unvisited` = 0.88.

This happens because SIC’s prior expects about 45 predictors. Each model
adds a few noise predictors, each of which has a small inclusion
probability, and the sweeps rarely repeat the same combination of them.
So the inclusion probabilities are the summary to read, not the
probability of any one model.

## Model averaging gives coefficients and predictions

The `coef` function returns the best model’s coefficients. With
`average = TRUE`, it returns the average over the 10 retained models,
weighted by their criterion:

``` r
rows <- c(1, match(truth, fit$var.names) + 1)
round(cbind(true = c(0, effect), best = coef(fit)[rows],
            average = coef(fit, average = TRUE)[rows]), 3)
```

    #>             true   best average
    #> (Intercept)  0.0 -0.061  -0.059
    #> X0010        1.5  1.431   1.425
    #> X0388       -1.2 -1.223  -1.219
    #> X0766        1.0  1.090   1.076
    #> X1144       -0.8 -0.762  -0.752
    #> X1522        0.6  0.483   0.500
    #> X1900       -0.5 -0.561  -0.565

On the test set, the best model and the model averages have these errors
against the true mean:

``` r
pred <- cbind(
  best      = predict(fit, x.test, average = FALSE),
  ic        = predict(fit, x.test),
  frequency = predict(fit, x.test, weights = "frequency"),
  rb        = predict(fit, x.test, weights = "rb")
)
round(apply(pred, 2, rmse, mu.test), 3)
```

    #>      best        ic frequency        rb 
    #>     0.341     0.271     0.210     0.207

The three averages weight the retained models in different ways:

- by their criterion (`ic`, the default);
- by their visit frequencies;
- by their Rao-Blackwellised model probabilities.

## A criterion that is too loose makes the size cap bind

The extended BIC (exBIC) adds 2 log(p) per predictor to the BIC penalty,
so it is stricter than SIC. BIC penalises log(n) per predictor and
ignores p, so it is looser. The three criteria can be compared on the
same data:

``` r
fit.ebic <- glmGibbs(y, x, criterion = "exBIC")
fit.bic  <- glmGibbs(y, x, criterion = "BIC")
```

    #> Warning: the BIC criterion implies a prior expecting 1000.0 predictors but 'max.size' is
    #> 23 (95% of recorded models at the cap): the inclusion probabilities are conditional on
    #> the cap; check their sensitivity to 'max.size' or use a criterion with a larger penalty
    #> (e.g. exBIC)

``` r
recovery_table(truth, effect, list(SIC = fit, exBIC = fit.ebic, BIC = fit.bic))
```

    #>   variable true.effect  SIC exBIC  BIC
    #> 1    X0010         1.5 TRUE  TRUE TRUE
    #> 2    X0388        -1.2 TRUE  TRUE TRUE
    #> 3    X0766         1.0 TRUE  TRUE TRUE
    #> 4    X1144        -0.8 TRUE  TRUE TRUE
    #> 5    X1522         0.6 TRUE  TRUE TRUE
    #> 6    X1900        -0.5 TRUE  TRUE TRUE

``` r
fits <- list(SIC = fit, exBIC = fit.ebic, BIC = fit.bic)
t(sapply(fits, function(f)
  c(recovery_counts(f$selected.vars, truth), prior.size = round(f$prior.size, 1),
    at.cap = f$at.cap)))
```

    #>       true.pos false.pos missed prior.size at.cap
    #> SIC          6         0      0       45.3  0.003
    #> exBIC        6         0      0        1.0  0.000
    #> BIC          6         0      0     1000.0  0.947

On these data, the three criteria select the same predictors. The
effects are strong enough for each of them. The difference is in the
size cap:

- exBIC’s implied prior expects 1 predictor, so it never comes near the
  cap.
- BIC’s implied prior expects 1000 of the 2000 predictors. So 95% of its
  recorded models sit at the cap, and `glmGibbs` warns that its
  inclusion probabilities are conditional on the cap.

A binding cap means the criterion is too loose for this many predictors,
and the chain is held by the cap rather than by the data. Use SIC or
exBIC instead, rather than raising `max.size`.

## Session information

``` r
sessionInfo()
```

    #> R version 4.6.1 (2026-06-24)
    #> Platform: x86_64-pc-linux-gnu
    #> Running under: Debian GNU/Linux 13 (trixie)
    #> 
    #> Matrix products: default
    #> BLAS:   /usr/lib/x86_64-linux-gnu/blas/libblas.so.3.12.1 
    #> LAPACK: /usr/lib/x86_64-linux-gnu/lapack/liblapack.so.3.12.1;  LAPACK version 3.12.0
    #> 
    #> locale:
    #>  [1] LC_CTYPE=en_US.UTF-8       LC_NUMERIC=C               LC_TIME=en_US.UTF-8       
    #>  [4] LC_COLLATE=en_US.UTF-8     LC_MONETARY=en_US.UTF-8    LC_MESSAGES=en_US.UTF-8   
    #>  [7] LC_PAPER=en_US.UTF-8       LC_NAME=C                  LC_ADDRESS=C              
    #> [10] LC_TELEPHONE=C             LC_MEASUREMENT=en_US.UTF-8 LC_IDENTIFICATION=C       
    #> 
    #> time zone: Australia/Sydney
    #> tzcode source: system (glibc)
    #> 
    #> attached base packages:
    #> [1] stats     graphics  grDevices utils     datasets  methods   base     
    #> 
    #> other attached packages:
    #> [1] IBGS_1.1.0
    #> 
    #> loaded via a namespace (and not attached):
    #>  [1] compiler_4.6.1  fastmap_1.2.0   cli_3.6.6       tools_4.6.1     htmltools_0.5.9
    #>  [6] otel_0.2.0      yaml_2.3.12     rmarkdown_2.32  knitr_1.52      xfun_0.61      
    #> [11] digest_0.6.39   rlang_1.3.0     evaluate_1.0.5
