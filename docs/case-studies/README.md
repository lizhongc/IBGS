# IBGS case studies

Each case study runs the standard IBGS pipeline on simulated data with a known
truth. The steps are:

1. fit the block Gibbs sampler;
2. check its convergence;
3. check the size cap;
4. read the inclusion probabilities;
5. predict by model averaging.

The sources are R Markdown files in this folder, and the pages are rendered from them.

| Case study | Model | Function |
|---|---|---|
| [Sparse linear regression](linear.md) | gaussian linear model, n = 300, p = 2000 | `glmGibbs()` |

To re-run a case study, install IBGS and render its source from this folder:

```r
rmarkdown::render("linear.Rmd")
```
