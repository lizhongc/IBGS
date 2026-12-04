## Helpers shared by the IBGS case studies (sourced by each .Rmd).

## n x p predictors with AR(1) correlation rho between neighbouring columns:
## cor(x[, j], x[, k]) = rho^|j - k|, each column standard normal.
ar1_design <- function(n, p, rho) {
  x <- matrix(rnorm(n * p), n, p)
  for (j in seq_len(p)[-1]) x[, j] <- rho * x[, j - 1] + sqrt(1 - rho^2) * x[, j]
  x
}

## Selected predictors against the truth: one row per predictor that is true or
## selected, with its effect and whether each fit selected it.
recovery_table <- function(truth, effect, fits) {
  vars <- union(truth, unlist(lapply(fits, `[[`, "selected.vars")))
  out <- data.frame(variable = vars, true.effect = effect[match(vars, truth)])
  for (k in names(fits)) out[[k]] <- vars %in% fits[[k]]$selected.vars
  out[order(is.na(out$true.effect), out$variable), ]
}

## True positives, false positives and missed true predictors of a selected set.
recovery_counts <- function(selected, truth) {
  c(true.pos = sum(selected %in% truth), false.pos = sum(!selected %in% truth),
    missed = sum(!truth %in% selected))
}

rmse <- function(a, b) sqrt(mean((a - b)^2))
