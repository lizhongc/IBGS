/*
 * cox.c -- the Cox proportional-hazards family: the Efron partial-likelihood
 * fit (Newton-Raphson), the Metropolis-within-Gibbs sampler step, and the
 * iterated-block-Gibbs orchestration.
 *
 * Consolidates the former cox_fit.c, cox_step.c, and cox_ibgs.c.  The original
 * per-module comment blocks below act as section banners.
 */
#include "ibgs.h"

#define USE_FC_LEN_T
#include <R_ext/BLAS.h>
#include <R_ext/Lapack.h>

/* FCONE passes the hidden Fortran string-length argument to the LAPACK UPLO flag
 * (no-op on toolchains without USE_FC_LEN_T). */
#ifndef FCONE
# define FCONE
#endif

#ifdef _OPENMP
#include <omp.h>
#endif

/*
 * cox_fit.c -- Cox proportional-hazards fit by Newton-Raphson on the Efron
 * partial likelihood, and the Cox information criteria.
 *
 * BACKGROUND: the Cox partial likelihood
 * --------------------------------------
 * The Cox model leaves the baseline hazard unspecified and estimates the
 * coefficients beta of the linear predictor eta_i = x_i' beta (NO intercept --
 * it cancels in the ratio below) by maximising the partial likelihood.  For data
 * with event/censoring times t_i and event indicator status_i, the risk set at a
 * time t is R(t) = { j : t_j >= t } (everyone still under observation).  With
 * Breslow's handling of ties the log partial likelihood is
 *
 *    l(beta) = sum_{i: event} w_i [ eta_i - log( sum_{j in R(t_i)} w_j e^{eta_j} ) ].
 *
 * Efron's approximation (the default in survival::coxph, and what we use) refines
 * the denominator when several events share the same time.  For a group D of d
 * tied events at one time, write S = sum over the whole risk set of w e^{eta} and
 * S_D = the same sum over just the d tied events; Efron replaces the single
 * log(S) by
 *
 *    sum_{l=0}^{d-1} (wbar) * log( S - (l/d) S_D ),   wbar = (sum_{i in D} w_i)/d,
 *
 * i.e. it removes the tied events from the risk pool in d equal fractional steps.
 * For the unweighted case wbar = 1 and this is the textbook Efron formula.
 *
 * FITTING: Newton-Raphson / Fisher scoring
 * ----------------------------------------
 * l(beta) is concave, so we maximise it by Newton's method: at each iteration
 * form the gradient U = dl/dbeta and the observed information I = -d^2 l/dbeta^2
 * (positive definite), solve I delta = U by Cholesky, and update beta += delta.
 * U and I are assembled in a single sweep of the observations in DESCENDING time
 * order, accumulating the running risk-set moments
 *    S   = sum_{R} w e^{eta},  Sx = sum_{R} w e^{eta} x,  Sxx = sum_{R} w e^{eta} x x',
 * so each iteration costs O(n q^2).  Warm-starting beta from a neighbouring
 * model's fit (the sampler proposes one-coordinate changes) makes most fits
 * converge in two or three steps.  From a warm start with large coefficients a
 * full Newton step can overshoot; a step that lowers l(beta) is halved (as in
 * survival::coxph).  l(beta), U and I are unchanged when every eta is shifted by
 * the same constant, so when max(eta) exceeds ETA_SHIFT the linear predictor is
 * shifted by its maximum before exp() instead of being clamped: every fit scores
 * the exact partial likelihood and returns its maximum.  When no two events
 * share a time (and the caller supplies the cxfst descriptor) a pass is the
 * O(n q) risk-set sweep plus two dsyrk updates (coxpassf) instead of the
 * O(n q^2) scalar sweep; data with tied events keep the general Efron sweep.
 *
 * The returned -2*partial-logLik is on the same scale as survival::coxph's
 * (-2*fit$loglik[2]) so the criteria built from it reproduce R's AIC()/BIC().
 */


#define COX_MAXIT 50      /* hard cap on Newton iterations                      */
#define COX_TOL   1e-9    /* relative log-likelihood change treated as converged */
#define ETA_SHIFT 30.0    /* above this max(eta), shift eta by its max before exp */
#define ETA_SPAN  500.0   /* eta range treated as a diverged Newton step          */

/*
 * Solve the symmetric positive-definite system A x = b by Cholesky.
 *
 * dpotrf then dpotrs (LAPACK) Cholesky-factor A = U'U and solve A x = b.  dpotrf
 * is LAPACK's Cholesky factorisation of a symmetric positive-definite matrix;
 * dpotrs applies that factor to solve the system.  Cox calls them for the Newton
 * step I delta = U, where A is the q x q observed information matrix and b its
 * score vector.
 *
 * Argument map.  A holds the information matrix as a full symmetric q x q array,
 * so its lower triangle in row-major order is byte-for-byte the upper triangle in
 * column-major order; we pass UPLO="U" with leading dimension q -- no transpose.
 * dpotrf overwrites A's (upper) triangle with the factor U and returns the order
 * of the first non-positive-definite leading minor in info (0 = success).  dpotrs
 * takes nrhs=1, the same A and leading dimension q, and overwrites its right-hand
 * side, so we copy b into x first and pass x, which returns the Newton step delta.
 * FCONE passes the hidden Fortran length of the "U" flag.
 *
 * The factorisation doubles as a rank check: a non-zero info, or any pivot with
 * U[r,r]^2 <= 1e-12, means the information matrix is singular (collinear columns),
 * so we return 1 and the caller rejects the model.  The 1e-12 pivot floor matches
 * the previous hand-rolled solver.
 *
 * Equivalent R operation: x <- solve(A, b) for symmetric positive-definite A.
 * Netlib references: LAPACK dpotrf, dpotrs.
 */
static int coxchols(double *A, const double *b, double *x, int q)
{
    int r, info, one = 1;
    F77_CALL(dpotrf)("U", &q, A, &q, &info FCONE);
    if (info != 0) return 1;                       /* not PD -> singular model    */
    for (r = 0; r < q; r++)
        if (A[r * q + r] <= 1e-6) return 1;        /* pivot^2 <= 1e-12: collinear */
    for (r = 0; r < q; r++) x[r] = b[r];
    F77_CALL(dpotrs)("U", &q, &one, A, &q, x, &q, &info FCONE);
    return 0;
}

double coxicval(double m2pll, int npred, int d, int info, double gamma, int p0)
{
    /* Cox has no intercept and no dispersion, so the parameter count is npred.
     * The effective sample size is the number of events d (BIC/AICc/exBIC/SIC). */
    switch (info)
    {
    case 0: return m2pll + 2.0 * npred;                                        /* AIC   */
    case 1: return m2pll + log((double) d) * npred;                            /* BIC   */
    case 2: return m2pll + 2.0 * npred + 2.0 * npred * (npred + 1.0) / ((double) d - npred - 1.0); /* AICc */
    case 3: return m2pll + log((double) d) * npred + 2.0 * gamma * npred * log((double) p0); /* exBIC */
    case 4: return m2pll + npred * log((double) p0) * log(log((double) d));   /* SIC   */
    default: return m2pll + 2.0 * npred;
    }
}

/*
 * One Newton pass of the untied fast path (see cxfst in ibgs.h): the partial
 * log-likelihood, score U and information Imat at the linear predictor eta with
 * r = e^eta, for the q columns Dfull[, active].  Every event has its own time
 * (other observations may share it), so each Efron term has one death and
 *   l = sum_e w_e (eta_e - log S_e),   U = sum_e w_e (x_e - mu_e),
 *   I = sum_e w_e (Sxx_e / S_e - mu_e mu_e') = X' diag(c) X - M'M,
 * where S_e, mu_e are the risk-set sum and mean at event e's time,
 * c_j = w_j r_j sum_{e: j in R_e} w_e / S_e, and row e of M is sqrt(w_e) mu_e.
 * The running sweep costs O(n q); the two rank-k updates replace the O(n q^2)
 * scalar loop.  Only the upper triangle of Imat is filled, which is what
 * coxchols reads.  Returns the log-likelihood.
 */
static double coxpassf(const int *status, const double *pw, const double *Dfull, const int *active, int n, int q, const int *order, const double *eta, const double *r, const cxfst *fs, double *U, double *Imat)
{
    double *wro  = fs->wro;
    double *cum  = fs->cum;
    double *cvec = fs->cvec;
    double *Z    = fs->Z;
    double *M    = fs->M;
    int nev = fs->nev;
    int idx, e, a;
    double loglik = 0.0;
    double S = 0.0;

    (void) status;   /* the event positions in fs->evp already encode it */

    /* risk-set sums in descending time; S at a time is read at its group end */
    for (idx = 0; idx < n; idx++)
    {
        int j = order[idx];
        wro[idx] = pw[j] * r[j];
        S += wro[idx];
        cum[idx] = S;
        cvec[idx] = 0.0;
    }
    for (e = 0; e < nev; e++)
    {
        int ip = fs->evp[e];
        int g  = fs->gend[ip];
        int j  = order[ip];
        loglik += pw[j] * (eta[j] - log(cum[g]));
        cvec[g] += pw[j] / cum[g];
    }

    /* c_j: event e reaches every position up to its group end g, so c is the
     * reverse cumulative sum of the w_e / S_e deposited at g */
    double acc = 0.0;
    for (idx = n - 1; idx >= 0; idx--)
    {
        acc += cvec[idx];
        cvec[idx] = sqrt(wro[idx] * acc);
    }

    /* per column: score, scaled event means (rows of M) and the rows of Z */
    for (a = 0; a < q; a++)
    {
        const double *Da = Dfull + (size_t) active[a] * n;
        double *Za = Z + (size_t) a * n;
        double *Ma = M + (size_t) a * nev;
        double sx = 0.0;
        double ua = 0.0;
        int pos = 0;
        for (e = 0; e < nev; e++)
        {
            int ip = fs->evp[e];
            int g  = fs->gend[ip];
            int j  = order[ip];
            while (pos <= g)
            {
                sx += wro[pos] * Da[order[pos]];
                pos++;
            }
            double mu = sx / cum[g];
            ua += pw[j] * (Da[j] - mu);
            Ma[e] = sqrt(pw[j]) * mu;
        }
        U[a] = ua;
        for (idx = 0; idx < n; idx++) Za[idx] = cvec[idx] * Da[order[idx]];
    }

    /*
     * dsyrk (BLAS level 3) forms the symmetric rank-k update C := alpha A'A +
     * beta C.  It is called twice to build the information matrix without the
     * O(n q^2) scalar sweep: first Imat := Z'Z (A = Z, n x q, leading dimension
     * n; beta = 0 overwrites Imat), then Imat := Imat - M'M (A = M, nev x q,
     * leading dimension nev; alpha = -1, beta = 1).  UPLO = "U" fills the upper
     * triangle of the q x q column-major Imat (leading dimension q), which is the
     * triangle coxchols passes to dpotrf; TRANS = "T" selects A'A.  The result is
     * the observed information of the untied Efron (= Breslow) partial likelihood.
     * Equivalent R operation: crossprod(Z) - crossprod(M).
     * Netlib references: BLAS dsyrk.
     */
    double one = 1.0;
    double zero = 0.0;
    double mone = -1.0;
    F77_CALL(dsyrk)("U", "T", &q, &n, &one, Z, &n, &zero, Imat, &q FCONE FCONE);
    if (nev > 0)
        F77_CALL(dsyrk)("U", "T", &q, &nev, &mone, M, &nev, &one, Imat, &q FCONE FCONE);
    return loglik;
}

/*
 * Efron partial log-likelihood at a given linear predictor.
 *
 * eta (length n) is the linear predictor of every observation and order its
 * descending-time order; r (length n) is scratch for exp(eta).  The sweep is the
 * log-likelihood part of coxfit's general Efron sweep: the risk-set sum S grows
 * as time falls, and at the end of each tie group with dcount events (weight sum
 * dw, risk-set share SD) it adds sum_e w_e eta_e - sum_l (dw / dcount)
 * log(S - (l / dcount) SD).  eta is shifted by its maximum before exp when that
 * is large; the shift cancels in the log-likelihood.  O(n).  Used for the
 * one-step score, where only the log-likelihood at the stepped coefficients is
 * needed.  eta is overwritten by the shifted values.
 */
static double coxll(const double *time, const int *status, const double *pw, const int *order, int n, double *eta, double *r)
{
    int i, idx;
    double emax = eta[0];
    for (i = 1; i < n; i++)
    {
        if (eta[i] > emax) emax = eta[i];
    }
    if (emax > ETA_SHIFT)
    {
        for (i = 0; i < n; i++) eta[i] -= emax;
    }
    for (i = 0; i < n; i++) r[i] = exp(eta[i]);

    double loglik = 0.0;
    double S = 0.0;
    double SD = 0.0;
    double dw = 0.0;
    double ldeath = 0.0;
    int dcount = 0;
    for (idx = 0; idx < n; idx++)
    {
        int j = order[idx];
        double wr = pw[j] * r[j];
        S += wr;
        if (status[j])
        {
            dcount++;
            dw += pw[j];
            ldeath += pw[j] * eta[j];
            SD += wr;
        }
        int last = (idx == n - 1) || (time[order[idx + 1]] != time[j]);
        if (last && dcount > 0)
        {
            double phi = dw / (double) dcount;
            loglik += ldeath;
            for (int l = 0; l < dcount; l++)
            {
                double denom = S - ((double) l / (double) dcount) * SD;
                if (denom < 1e-300) denom = 1e-300;
                loglik -= phi * log(denom);
            }
        }
        if (last)
        {
            SD = 0.0;
            dw = 0.0;
            ldeath = 0.0;
            dcount = 0;
        }
    }
    return loglik;
}

int coxfit(const double *time, const int *status, const double *pw, const double *Dfull, const int *active, int n, int q, const int *order, int maxit, double *wq, double *wn, double *m2pll, const double *b0, double *bout, const cxfst *fs)
{
    /* carve the q-sized scratch out of wq (needs >= 3*q*q + 7*q doubles) */
    double *Imat  = wq;                 /* q x q observed information      */
    double *Sxx   = Imat + (size_t) q * q;  /* q x q running risk-set 2nd mom. */
    double *SDxx  = Sxx  + (size_t) q * q;  /* q x q tied-death 2nd moment     */
    double *U     = SDxx + (size_t) q * q;  /* q   gradient                    */
    double *Sx    = U    + q;               /* q   running risk-set 1st moment */
    double *SDx   = Sx   + q;               /* q   tied-death 1st moment        */
    double *dnum  = SDx  + q;               /* q   tied-death numerator sum w*x */
    double *numx  = dnum + q;               /* q   per-step numerator (temp)    */
    double *delta = numx + q;               /* q   Newton step (solution)       */
    double *beta  = delta + q;              /* q   current coefficients         */

    double *eta = wn;                   /* n   linear predictor             */
    double *r   = wn + n;               /* n   e^{eta} (shifted if needed)  */

    int it, a, b, i, idx;
    int qq = q * q;

    #define DCOL(c) (Dfull + (size_t) active[c] * n)

    for (a = 0; a < q; a++) beta[a] = (b0 ? b0[a] : 0.0);

    double loglik = 0.0, prev = 0.0;
    int conv = 0;
    int pend = 0;   /* 1 while beta is a halved step not yet evaluated */
    int fast = (fs != NULL && q <= fs->zcap);   /* untied fast path (coxpassf) */

    for (it = 0; it < maxit; it++)
    {
        /* linear predictor and its exponential for every observation */
        for (i = 0; i < n; i++) eta[i] = 0.0;
        for (a = 0; a < q; a++)
        {
            const double *Da = DCOL(a);
            double ba = beta[a];
            for (i = 0; i < n; i++) eta[i] += Da[i] * ba;
        }

        /* A linear predictor spanning more than ETA_SPAN (risk ratios beyond
         * e^500) comes only from a diverged step: halve it back towards the last
         * evaluated point, or restart from beta = 0 if the warm start itself is
         * that far out. */
        double emax = eta[0];
        double emin = eta[0];
        for (i = 1; i < n; i++)
        {
            if (eta[i] > emax) emax = eta[i];
            if (eta[i] < emin) emin = eta[i];
        }
        int wide = (emax - emin > ETA_SPAN);
        if (wide && it == 0)
        {
            for (a = 0; a < q; a++) beta[a] = 0.0;
            for (i = 0; i < n; i++) eta[i] = 0.0;
            emax = 0.0;
        }
        else if (wide)
        {
            for (a = 0; a < q; a++)
            {
                delta[a] *= 0.5;
                beta[a] -= delta[a];
            }
            pend = 1;
            continue;
        }
        pend = 0;

        /* exp() without overflow: shift eta by its maximum when that is large.
         * The shift cancels in l(beta), U and I (eta and r are used together
         * below), so it changes nothing but the floating-point range. */
        if (emax > ETA_SHIFT)
            for (i = 0; i < n; i++) eta[i] -= emax;
        for (i = 0; i < n; i++) r[i] = exp(eta[i]);

        if (fast)
        {
            loglik = coxpassf(status, pw, Dfull, active, n, q, order, eta, r, fs, U, Imat);
        }
        else
        {
            /* zero the accumulators that persist across the whole sweep */
            loglik = 0.0;
            for (a = 0; a < q; a++)
            {
                U[a] = 0.0;
                Sx[a] = 0.0;
            }
            for (a = 0; a < qq; a++)
            {
                Imat[a] = 0.0;
                Sxx[a] = 0.0;
            }
            double S = 0.0;

            /* tied-death accumulators (reset after each tie group is processed) */
            double SD = 0.0, dw = 0.0, ldeath = 0.0;
            int dcount = 0;
            for (a = 0; a < q; a++)
            {
                SDx[a] = 0.0;
                dnum[a] = 0.0;
            }
            for (a = 0; a < qq; a++) SDxx[a] = 0.0;

            /* sweep observations in DESCENDING time order; order[] is sorted so that
             * equal times are consecutive.  When the time changes we have a complete
             * risk set R(t) for the just-finished group, so we process its events. */
            for (idx = 0; idx < n; idx++)
            {
                int j  = order[idx];
                double wr = pw[j] * r[j];

                /* add j to the running risk-set moments (R(t) grows as time falls) */
                S += wr;
                for (a = 0; a < q; a++)
                {
                    double xa = DCOL(a)[j];
                    Sx[a] += wr * xa;
                    double *Sxxa = Sxx + (size_t) a * q;
                    for (b = 0; b < q; b++) Sxxa[b] += wr * xa * DCOL(b)[j];
                }
                if (status[j])                 /* accumulate the tied-death sums */
                {
                    dcount++;
                    dw += pw[j];
                    ldeath += pw[j] * eta[j];
                    SD += wr;
                    for (a = 0; a < q; a++)
                    {
                        double xa = DCOL(a)[j];
                        dnum[a]  += pw[j] * xa;
                        SDx[a]   += wr * xa;
                        double *SDxxa = SDxx + (size_t) a * q;
                        for (b = 0; b < q; b++) SDxxa[b] += wr * xa * DCOL(b)[j];
                    }
                }

                /* is idx the last member of this time group?  (end, or next time
                 * differs).  order is descending, so a new index with a smaller time
                 * closes the group. */
                int last = (idx == n - 1) || (time[order[idx + 1]] != time[j]);
                if (last && dcount > 0)
                {
                    /* Efron tie contribution to loglik, gradient U and information I */
                    double phi = dw / (double) dcount;
                    loglik += ldeath;
                    for (a = 0; a < q; a++) U[a] += dnum[a];
                    for (int l = 0; l < dcount; l++)
                    {
                        double frac  = (double) l / (double) dcount;
                        double denom = S - frac * SD;
                        if (denom < 1e-300) denom = 1e-300;
                        loglik -= phi * log(denom);
                        for (a = 0; a < q; a++) numx[a] = Sx[a] - frac * SDx[a];
                        double inv = 1.0 / denom;
                        for (a = 0; a < q; a++) U[a] -= phi * numx[a] * inv;
                        for (a = 0; a < q; a++)
                        {
                            double *Ia   = Imat + (size_t) a * q;
                            double *Sxxa = Sxx  + (size_t) a * q;
                            double *SDxxa= SDxx + (size_t) a * q;
                            double na = numx[a];
                            for (b = 0; b < q; b++)
                            {
                                double mxx = Sxxa[b] - frac * SDxxa[b];
                                Ia[b] += phi * (mxx * inv - na * numx[b] * inv * inv);
                            }
                        }
                    }
                    /* reset the death accumulators for the next tie group */
                    SD = 0.0;
                    dw = 0.0;
                    ldeath = 0.0;
                    dcount = 0;
                    for (a = 0; a < q; a++)
                    {
                        SDx[a] = 0.0;
                        dnum[a] = 0.0;
                    }
                    for (a = 0; a < qq; a++) SDxx[a] = 0.0;
                }
                else if (last)
                {
                    /* group with no events: nothing to score, just clear death sums
                     * (they are zero already, but keep the invariant explicit) */
                    SD = 0.0;
                    dw = 0.0;
                    ldeath = 0.0;
                    dcount = 0;
                    for (a = 0; a < q; a++)
                    {
                        SDx[a] = 0.0;
                        dnum[a] = 0.0;
                    }
                }
            }
        }

        /* convergence on the partial log-likelihood */
        if (it > 0 && fabs(loglik - prev) < COX_TOL * (fabs(loglik) + COX_TOL))
        {
            conv = 1;
            break;
        }

        /* Step-halving, part 2: the partial likelihood is concave, so a full
         * Newton step that lowers it (by more than the convergence tolerance
         * above) overshot; halve it, as survival::coxph does.  A fit that never
         * overshoots takes exactly the plain Newton path. */
        if (it > 0 && !(loglik > prev))
        {
            for (a = 0; a < q; a++)
            {
                delta[a] *= 0.5;
                beta[a] -= delta[a];
            }
            pend = 1;
            continue;
        }
        prev = loglik;

        /* Newton step: solve I delta = U, then beta += delta */
        if (coxchols(Imat, U, delta, q))   /* singular */
        {
            return 1;
        }
        for (a = 0; a < q; a++) beta[a] += delta[a];
    }

    /* a MAXIT exit in the middle of halving: return the last evaluated point */
    if (pend)
    {
        for (a = 0; a < q; a++) beta[a] -= delta[a];
        loglik = prev;
    }
    (void) conv;   /* best-effort: even a MAXIT exit returns a usable fit */

    /* One-step score (maxit == 1): the loop evaluated the start b0 and took one
     * Newton step; score the stepped coefficients by the exact partial
     * log-likelihood there.  No step-halving: any coefficient vector is a valid
     * parameter value, so the score is never below the model's maximum -2 log PL. */
    if (maxit == 1)
    {
        for (i = 0; i < n; i++) eta[i] = 0.0;
        for (a = 0; a < q; a++)
        {
            const double *Da = DCOL(a);
            double ba = beta[a];
            for (i = 0; i < n; i++) eta[i] += Da[i] * ba;
        }
        loglik = coxll(time, status, pw, order, n, eta, r);
    }
    #undef DCOL

    *m2pll = -2.0 * loglik;
    if (bout)
        for (a = 0; a < q; a++) bout[a] = beta[a];
    return 0;
}
/*
 * cox_step.c -- Metropolis-within-Gibbs sampler over Cox model indicators.
 *
 * Mirrors gibbs_step.c (the GLM sampler) but for the Cox proportional-hazards
 * model.  A model is a binary inclusion vector over the p1 toggleable predictors
 * (the trailing p2 columns are always in); runcoxgb() performs a random-scan
 * Metropolis-within-Gibbs walk over {0,1}^p1, accepting a one-coordinate flip
 * with probability A = min(1, exp{k * (IC_current - IC_proposed)}).  Lower IC is
 * better, so improving flips are always accepted and worsening ones accepted with
 * a probability that decays in the IC increase; k tunes the greediness.  Visit
 * frequencies estimate marginal inclusion probabilities.
 *
 * Each candidate model's information criterion is the Efron partial-likelihood
 * fit from coxfit() plus the Cox penalty from coxicval().  Four things keep
 * the per-model cost down:
 *   (1) the observations are sorted by time ONCE per run (the risk sets are the
 *       same for every candidate model), so each fit is a single linear sweep;
 *   (2) each fit warm-starts from the current model's coefficients -- a proposal
 *       differs from the current model in only one indicator -- so Newton's
 *       method converges in a few steps;
 *   (3) each score is cached per chain in a hash table keyed by its
 *       active-column list (a one-step score by the target model and the added
 *       column, since it depends on the model it starts from), so a proposal
 *       made again is not refitted.  Chains under a strict criterion (exBIC) sit
 *       on one model for many sweeps and re-propose the same neighbours, so most
 *       proposals are served from the cache.  A cached proposal that is accepted
 *       is refitted to recover its coefficients for the warm start.  A cached
 *       value differs from a refit only by the Newton tolerance (relative 1e-9).
 *       When the table is 70% full, new scores are computed without being stored.
 *   (4) as in the GLM sampler, an addition is scored by ONE Newton step from the
 *       current coefficients with a zero for the new column, and the criterion
 *       at the stepped coefficients (exact partial likelihood there).  Those
 *       coefficients are a valid parameter value, so the one-step criterion is
 *       never below the converged one: the score can only refuse an addition the
 *       exact score would accept.  On the untied fast path the current model's
 *       risk-set quantities and information are computed once per accepted move
 *       (coxstepb), so a candidate costs O(n q) (coxstep1, a bordered Newton
 *       step); with tied event times, or past the fast-path capacity, it is a
 *       one-iteration coxfit.  Removals are fitted to convergence, and an
 *       accepted addition is refitted to convergence before it becomes the
 *       current model, so every recorded criterion is exact.  With exch = 1 the
 *       second stage of delayed acceptance (Christen and Fox 2005) corrects the
 *       one-step error, so the chain targets exp(-k IC) exactly; the
 *       Rao-Blackwell terms still use the first-stage score.
 */


/* rng == NULL -> R's unif_rand (main thread); else the thread-safe generator. */
#define UNIF(rng) ((rng) ? rngunif(rng) : unif_rand())

/* Sort (time, index) pairs by time DESCENDING; stateless comparator so the sort
 * is thread-safe (no shared/global time pointer).  Ties keep equal times
 * contiguous, which is all coxfit needs to detect tie groups.  tit is declared
 * in ibgs.h (it is a field of the reusable workspace). */
static int ticmpdsc(const void *a, const void *b)
{
    const tit *x = (const tit *) a, *y = (const tit *) b;
    if (x->t < y->t) return  1;
    if (x->t > y->t) return -1;
    return (x->idx > y->idx) - (x->idx < y->idx);
}

/* Fit the q-predictor Cox model in `active` and return its information criterion;
 * sets *ok = 0 if the fit fails.  maxit = COX_MAXIT fits to convergence; maxit = 1
 * returns the one-step score (one Newton step from b0, criterion at the stepped
 * coefficients), never below the converged criterion.  On success the
 * coefficients are left in bprop for a possible warm-start commit. */
static double coxmodic(const double *time, const int *status, const double *pw, const double *X, const int *active, int n, int q, const int *order, int maxit, double *wq, double *wn, int d, int info, double gamma, int p0, const double *b0, double *bprop, int *ok, const cxfst *fs)
{
    double m2pll;
    if (coxfit(time, status, pw, X, active, n, q, order, maxit, wq, wn, &m2pll, b0, bprop, fs))
    {
        *ok = 0;
        return 0.0;
    }
    *ok = 1;
    return coxicval(m2pll, q, d, info, gamma, p0);
}

#define COX_HCAP (1 << 16)                 /* model-cache slots per workspace (power of 2) */
#define COX_HLIM ((COX_HCAP / 10) * 7)     /* stop inserting at 70% load                  */

/* Two independent hashes of a model's active-column list (q sorted indices):
 * a 64-bit FNV-1a key (never 0, which marks an empty slot) and a 32-bit check,
 * so a false match needs both to collide. */
static void coxhash(const int *active, int q, uint64_t *h1, uint32_t *h2)
{
    uint64_t a = 1469598103934665603ULL ^ (uint64_t) q;
    uint32_t b = 2166136261U ^ (uint32_t) (q * 2654435761U);
    for (int c = 0; c < q; c++)
    {
        a ^= (uint64_t) (active[c] + 1);
        a *= 1099511628211ULL;
        b = (b ^ (uint32_t) (active[c] + 7)) * 16777619U;
        b ^= b >> 13;
    }
    a ^= a >> 29;
    *h1 = a ? a : 1;
    *h2 = b;
}

/* Cache key of the one-step score of adding column j to reach the model with keys
 * (h1, h2).  The score depends on the model it starts from, which is the target
 * without j, so (target, j) identifies it; mixing j into both keys keeps these
 * entries apart from the converged criteria stored under the plain keys. */
static void coxhstep(uint64_t h1, uint32_t h2, int j, uint64_t *k1, uint32_t *k2)
{
    uint64_t a = h1 ^ (0x9E3779B97F4A7C15ULL * (uint64_t) (j + 1));
    a ^= a >> 31;
    a *= 0xBF58476D1CE4E5B9ULL;
    a ^= a >> 27;
    *k1 = a ? a : 1;
    *k2 = (h2 ^ (0x85EBCA6BU * (uint32_t) (j + 1))) ^ 0xA5A5A5A5U;
}

/* Probe the model cache (linear probing).  Returns the slot holding (h1, h2),
 * or -(s + 1) where s is the empty slot at which it would be inserted. */
static int coxhfind(const cxwst *ws, uint64_t h1, uint32_t h2)
{
    int s = (int) (h1 & (COX_HCAP - 1));
    while (ws->hkey[s])
    {
        if (ws->hkey[s] == h1 && ws->hchk[s] == h2) return s;
        s = (s + 1) & (COX_HCAP - 1);
    }
    return -(s + 1);
}

/* Store (ok, ic) under the keys (h1, h2): overwrite an existing entry, or insert
 * while the table holds fewer than COX_HLIM entries (*hn counts them). */
static void coxhset(cxwst *ws, uint64_t h1, uint32_t h2, int ok, double ic, int *hn)
{
    int slot = coxhfind(ws, h1, h2);
    if (slot < 0)
    {
        if (*hn >= COX_HLIM) return;
        slot = -slot - 1;
        ws->hkey[slot] = h1;
        ws->hchk[slot] = h2;
        (*hn)++;
    }
    ws->hok[slot] = ok;
    ws->hic[slot] = ic;
}

/*
 * Shared state for the one-step scores of additions to the current model (untied
 * fast path only).  A candidate A + {j} starts from (beta_A, 0), so its linear
 * predictor, and with it every risk-set quantity, is the current model's for every
 * j.  This computes them once: eta = X_A beta_A (ws->etac), the risk-set sums and
 * sqrt(c) of cxfst (ws->wroc, cumc, cvecc), the Z and M panels of the A columns
 * (ws->Zc, Mc), the score U_A (ws->Uc), and the information I_AA, which coxchols
 * Cholesky-factors in place in ws->Ic while solving a = I_AA^{-1} U_A (ws->ac).
 *   X     : the n x P design; cact[0..q-1] the current columns, bfull their
 *           coefficients (indexed by design column).
 *   fs    : the chain's untied fast path (positions, event list).
 * Returns 0, or 1 if I_AA is singular (the caller then scores by coxfit).
 */
static int coxstepb(const int *status, const double *pw, const double *X, const int *cact, const double *bfull, int n, int q, const int *order, const cxfst *fs, cxwst *ws)
{
    int i, a;
    double *etac = ws->etac;
    double *etas = ws->etas;
    for (i = 0; i < n; i++) etac[i] = 0.0;
    for (a = 0; a < q; a++)
    {
        const double *Da = X + (size_t) cact[a] * n;
        double ba = bfull[cact[a]];
        for (i = 0; i < n; i++) etac[i] += Da[i] * ba;
    }
    double emax = etac[0];
    for (i = 1; i < n; i++)
    {
        if (etac[i] > emax) emax = etac[i];
    }
    double shift = (emax > ETA_SHIFT) ? emax : 0.0;
    for (i = 0; i < n; i++)
    {
        etas[i] = etac[i] - shift;
        ws->rc[i] = exp(etas[i]);
    }

    cxfst fc = *fs;
    fc.wro  = ws->wroc;
    fc.cum  = ws->cumc;
    fc.cvec = ws->cvecc;
    fc.Z    = ws->Zc;
    fc.M    = ws->Mc;
    coxpassf(status, pw, X, cact, n, q, order, etas, ws->rc, &fc, ws->Uc, ws->Ic);
    return coxchols(ws->Ic, ws->Uc, ws->ac, q);
}

/*
 * One-step score of adding column j to the current model, from the state built by
 * coxstepb (q current columns).  The information of A + {j} at (beta_A, 0) is the
 * bordered matrix [I_AA, I_Aj; I_jA, I_jj] with I_Aj = Z_A' z_j - M_A' m_j and
 * I_jj = z_j' z_j - m_j' m_j (z_j, m_j the column's Z and M entries, see cxfst),
 * and its score is (U_A, U_j).  With t = I_AA^{-1} I_Aj and the Schur complement
 * s = I_jj - I_Aj' t, the Newton step is
 *   delta_j = (U_j - I_Aj' a) / s,   delta_A = a - t delta_j,   a = I_AA^{-1} U_A,
 * so a candidate costs O(n q) (two matrix-vector products and the new linear
 * predictor) instead of the O(n q^2) information of a direct one-step fit.  The
 * criterion is then the exact partial log-likelihood at (beta_A + delta_A,
 * delta_j), as in coxfit with maxit = 1.
 * Writes -2 log PL to *m2pll and returns 0; returns 1 if s <= 1e-12 (the new
 * column is collinear with the model, the pivot test of coxchols).
 */
static int coxstep1(const double *time, const int *status, const double *pw, const double *X, int j, int n, int q, const int *order, const cxfst *fs, cxwst *ws, double *m2pll)
{
    const double *xj = X + (size_t) j * n;
    const double *wro = ws->wroc;
    const double *cum = ws->cumc;
    const double *cvec = ws->cvecc;
    double *zj = ws->zj;
    double *mj = ws->mj;
    double *tj = ws->tj;
    double *ijv = ws->ij;
    int nev = fs->nev;
    int i, a, e, idx;

    /* the column's Z entries, score and scaled event means (coxpassf's per-column loop) */
    double zz = 0.0;
    for (idx = 0; idx < n; idx++)
    {
        zj[idx] = cvec[idx] * xj[order[idx]];
        zz += zj[idx] * zj[idx];
    }
    double sx = 0.0;
    double uj = 0.0;
    double mm = 0.0;
    int pos = 0;
    for (e = 0; e < nev; e++)
    {
        int ip = fs->evp[e];
        int g  = fs->gend[ip];
        int obs = order[ip];
        while (pos <= g)
        {
            sx += wro[pos] * xj[order[pos]];
            pos++;
        }
        double mu = sx / cum[g];
        uj += pw[obs] * (xj[obs] - mu);
        mj[e] = sqrt(pw[obs]) * mu;
        mm += mj[e] * mj[e];
    }
    double ijj = zz - mm;

    double s = ijj;
    double dj;
    if (q > 0)
    {
        /*
         * dgemv (BLAS level 2) forms y := alpha A' x + beta y.  Called twice for
         * the cross-information I_Aj: first ijv := Zc' zj (A = Zc, n x q, leading
         * dimension n; beta = 0 overwrites ijv), then ijv := ijv - Mc' mj (A = Mc,
         * nev x q, leading dimension nev; alpha = -1, beta = 1).  TRANS = "T"
         * selects A'; increments 1.  This is the off-diagonal block of the
         * bordered information X' diag(c) X - M'M of the untied partial likelihood.
         * Equivalent R operation: crossprod(Zc, zj) - crossprod(Mc, mj).
         * Netlib references: BLAS dgemv.
         */
        double one = 1.0;
        double zero = 0.0;
        double mone = -1.0;
        int inc1 = 1;
        F77_CALL(dgemv)("T", &n, &q, &one, ws->Zc, &n, zj, &inc1, &zero, ijv, &inc1 FCONE);
        if (nev > 0)
            F77_CALL(dgemv)("T", &nev, &q, &mone, ws->Mc, &nev, mj, &inc1, &one, ijv, &inc1 FCONE);

        /*
         * dpotrs (LAPACK) solves A x = b with the Cholesky factor of A from dpotrf.
         * Ic holds the factor U of I_AA (upper, q x q, leading dimension q) left by
         * coxchols in coxstepb; the right-hand side tj (nrhs = 1, leading
         * dimension q) starts as I_Aj and is overwritten by t = I_AA^{-1} I_Aj, the
         * coefficient of the bordered solve.  info is non-zero only for invalid
         * arguments.  FCONE passes the hidden length of "U".
         * Equivalent R operation: backsolve(U, forwardsolve(t(U), ijv)).
         * Netlib references: LAPACK dpotrs.
         */
        int info;
        for (a = 0; a < q; a++) tj[a] = ijv[a];
        F77_CALL(dpotrs)("U", &q, &inc1, ws->Ic, &q, tj, &q, &info FCONE);
        double ita = 0.0;
        for (a = 0; a < q; a++)
        {
            s -= ijv[a] * tj[a];
            ita += ijv[a] * ws->ac[a];
        }
        if (!(s > 1e-12)) return 1;
        dj = (uj - ita) / s;
        for (a = 0; a < q; a++) tj[a] = ws->ac[a] - tj[a] * dj;   /* delta_A */
    }
    else
    {
        if (!(s > 1e-12)) return 1;
        dj = uj / s;
    }

    /* the stepped linear predictor and the exact partial log-likelihood there */
    double *eta = ws->etas;
    for (i = 0; i < n; i++) eta[i] = ws->etac[i] + xj[i] * dj;
    for (a = 0; a < q; a++)
    {
        const double *Da = X + (size_t) ws->cact[a] * n;
        double da = tj[a];
        for (i = 0; i < n; i++) eta[i] += Da[i] * da;
    }
    *m2pll = -2.0 * coxll(time, status, pw, order, n, eta, ws->rc);
    return 0;
}

/* Allocate the Cox sampler workspace for up to capt predictors over n rows.
 * Uses R_Calloc (main thread only); on out of memory R_Calloc raises an R error
 * rather than returning. */
int cxwsallc(cxwst *ws, int capt, int n, int zcap)
{
    if (capt < 1) capt = 1;
    if (zcap < 1) zcap = 1;
    if (zcap > capt) zcap = capt;
    ws->capt = capt;
    ws->n    = n;

    ws->inc    = R_Calloc((size_t) capt, int);
    ws->active = R_Calloc((size_t) capt, int);
    ws->ord    = R_Calloc((size_t) capt, int);
    ws->order  = R_Calloc((size_t) (n > 0 ? n : 1), int);
    ws->bcols  = R_Calloc((size_t) capt, int);
    ws->s0     = R_Calloc((size_t) capt, int);
    ws->wq     = R_Calloc((size_t) 3 * capt * capt + 7 * capt, double);
    ws->wn     = R_Calloc((size_t) 2 * (n > 0 ? n : 1), double);
    ws->bfull  = R_Calloc((size_t) capt, double);
    ws->b0     = R_Calloc((size_t) capt, double);
    ws->bprop  = R_Calloc((size_t) capt, double);
    ws->fr     = R_Calloc((size_t) capt, double);
    ws->Xb     = R_Calloc((size_t) (n > 0 ? n : 1) * capt, double);
    ws->pairs  = R_Calloc((size_t) (n > 0 ? n : 1), tit);
    ws->hkey   = R_Calloc((size_t) COX_HCAP, uint64_t);
    ws->hchk   = R_Calloc((size_t) COX_HCAP, uint32_t);
    ws->hok    = R_Calloc((size_t) COX_HCAP, int);
    ws->hic    = R_Calloc((size_t) COX_HCAP, double);
    ws->zcap   = zcap;
    ws->gend   = R_Calloc((size_t) (n > 0 ? n : 1), int);
    ws->evp    = R_Calloc((size_t) (n > 0 ? n : 1), int);
    ws->wro    = R_Calloc((size_t) (n > 0 ? n : 1), double);
    ws->cum    = R_Calloc((size_t) (n > 0 ? n : 1), double);
    ws->cvec   = R_Calloc((size_t) (n > 0 ? n : 1), double);
    ws->Z      = R_Calloc((size_t) (n > 0 ? n : 1) * zcap, double);
    ws->M      = R_Calloc((size_t) (n > 0 ? n : 1) * zcap, double);
    ws->cact   = R_Calloc((size_t) zcap, int);
    ws->etac   = R_Calloc((size_t) (n > 0 ? n : 1), double);
    ws->etas   = R_Calloc((size_t) (n > 0 ? n : 1), double);
    ws->rc     = R_Calloc((size_t) (n > 0 ? n : 1), double);
    ws->wroc   = R_Calloc((size_t) (n > 0 ? n : 1), double);
    ws->cumc   = R_Calloc((size_t) (n > 0 ? n : 1), double);
    ws->cvecc  = R_Calloc((size_t) (n > 0 ? n : 1), double);
    ws->Zc     = R_Calloc((size_t) (n > 0 ? n : 1) * zcap, double);
    ws->Mc     = R_Calloc((size_t) (n > 0 ? n : 1) * zcap, double);
    ws->Ic     = R_Calloc((size_t) zcap * zcap, double);
    ws->Uc     = R_Calloc((size_t) zcap, double);
    ws->ac     = R_Calloc((size_t) zcap, double);
    ws->zj     = R_Calloc((size_t) (n > 0 ? n : 1), double);
    ws->mj     = R_Calloc((size_t) (n > 0 ? n : 1), double);
    ws->tj     = R_Calloc((size_t) zcap, double);
    ws->ij     = R_Calloc((size_t) zcap, double);
    return 0;
}

void cxwsfree(cxwst *ws)
{
    R_Free(ws->inc);
    R_Free(ws->active);
    R_Free(ws->ord);
    R_Free(ws->order);
    R_Free(ws->bcols);
    R_Free(ws->s0);
    R_Free(ws->wq);
    R_Free(ws->wn);
    R_Free(ws->bfull);
    R_Free(ws->b0);
    R_Free(ws->bprop);
    R_Free(ws->fr);
    R_Free(ws->Xb);
    R_Free(ws->pairs);
    R_Free(ws->hkey);
    R_Free(ws->hchk);
    R_Free(ws->hok);
    R_Free(ws->hic);
    R_Free(ws->gend);
    R_Free(ws->evp);
    R_Free(ws->wro);
    R_Free(ws->cum);
    R_Free(ws->cvec);
    R_Free(ws->Z);
    R_Free(ws->M);
    R_Free(ws->cact);
    R_Free(ws->etac);
    R_Free(ws->etas);
    R_Free(ws->rc);
    R_Free(ws->wroc);
    R_Free(ws->cumc);
    R_Free(ws->cvecc);
    R_Free(ws->Zc);
    R_Free(ws->Mc);
    R_Free(ws->Ic);
    R_Free(ws->Uc);
    R_Free(ws->ac);
    R_Free(ws->zj);
    R_Free(ws->mj);
    R_Free(ws->tj);
    R_Free(ws->ij);
}

int runcoxgb(const double *time, const int *status, const double *X, const double *pw, int n, int p1, int p2, const int *smod, int perm, int len, double k, double gamma, int p0, int info, int nvars, rngt *rng, int *omat, double *ofrq, double *orb, double *oic, rbmt *rbm, cxwst *wsi, int exch)
{
    int ptot = p1 + p2;
    int a, i;

    /* event count d = number of uncensored observations (effective sample size
     * for the Cox criteria), and the descending-time order of the observations,
     * both computed ONCE and reused for every candidate fit. */
    int d = 0;
    for (i = 0; i < n; i++) d += (status[i] != 0);

    /* Use the caller's workspace, or allocate a private one (main thread only)
     * when wsi is NULL; pointing the original locals at the workspace fields
     * keeps the sampler body below unchanged. */
    cxwst  wsl;
    cxwst *ws    = wsi;
    int    owned = 0;
    if (!ws)
    {
        cxwsallc(&wsl, ptot, n, nvars);
        ws    = &wsl;
        owned = 1;
    }
    int    *inc   = ws->inc;
    int    *active = ws->active;
    int    *ord    = ws->ord;
    int    *order  = ws->order;
    double *wq     = ws->wq;
    double *wn     = ws->wn;
    double *bfull  = ws->bfull;
    double *b0     = ws->b0;
    double *bprop  = ws->bprop;
    tit    *pairs  = ws->pairs;

    /* warm-start coefficient state is reused across blocks: clear it (a fresh
     * calloc gave the same zero start). */
    for (a = 0; a < ptot; a++) bfull[a] = 0.0;

    for (i = 0; i < n; i++)
    {
        pairs[i].t = time[i];
        pairs[i].idx = i;
    }
    qsort(pairs, n, sizeof(tit), ticmpdsc);
    for (i = 0; i < n; i++) order[i] = pairs[i].idx;

    /* Untied fast path (coxpassf), set up once per run from the time order:
     * the group end of every position and the event positions.  If any time
     * carries two or more events the Efron tie terms are needed, so every fit
     * keeps the general sweep (fsp = NULL). */
    int *gend = ws->gend;
    int *evp  = ws->evp;
    int nev = 0;
    int tied = 0;
    int gpos = n - 1;
    for (i = n - 1; i >= 0; i--)
    {
        if (i < n - 1 && time[order[i + 1]] != time[order[i]]) gpos = i;
        gend[i] = gpos;
    }
    for (i = 0; i < n; i++)
    {
        if (status[order[i]])
        {
            if (nev > 0 && gend[evp[nev - 1]] == gend[i]) tied = 1;
            evp[nev] = i;
            nev++;
        }
    }
    cxfst fs;
    fs.nev  = nev;
    fs.zcap = ws->zcap;
    fs.gend = gend;
    fs.evp  = evp;
    fs.wro  = ws->wro;
    fs.cum  = ws->cum;
    fs.cvec = ws->cvec;
    fs.Z    = ws->Z;
    fs.M    = ws->M;
    const cxfst *fsp = tied ? NULL : &fs;

    /* Translate the inclusion vector into the active-column list (column indices,
     * no intercept); qout = number of included predictors.  Also fill b0 with
     * the current model's coefficient for each active column (warm start). */
    #define BUILD_ACTIVE(qout)                                  \
        do {                                                     \
            int _q = 0;                                          \
            for (int _j = 0; _j < ptot; _j++)                    \
                if (inc[_j]) { active[_q] = _j; b0[_q] = bfull[_j]; _q++; } \
            (qout) = _q;                                        \
        } while (0)

    /* On accepting a model, store its fitted coefficients (bprop) as the new
     * current state, indexed by design column, so the NEXT proposal can warm-start
     * from them. */
    #define COMMIT_BETA(qc)                                       \
        do {                                                      \
            for (int _a = 0; _a < ptot; _a++) bfull[_a] = 0.0;  \
            for (int _r = 0; _r < (qc); _r++)                    \
                bfull[active[_r]] = bprop[_r];                   \
        } while (0)

    /* ----- initial state ----- */
    int nsel = 0;
    for (a = 0; a < p1; a++)
    {
        inc[a] = smod[a] ? 1 : 0;
        nsel += inc[a];
    }
    for (a = p1; a < ptot; a++)
    {
        inc[a] = 1;
        nsel += 1;
    }

    int q, ok = 0;
    BUILD_ACTIVE(q);
    double curic = R_PosInf;
    if (q > 0)
        curic = coxmodic(time, status, pw, X, active, n, q, order, COX_MAXIT, wq, wn, d, info, gamma, p0, b0, bprop, &ok, fsp);
    if (!ok)
        curic = R_PosInf;
    else
        COMMIT_BETA(q);

    if (ofrq)
        for (a = 0; a < p1; a++) ofrq[a] = 0.0;
    if (orb)
        for (a = 0; a < p1; a++) orb[a] = 0.0;

    /* model cache (header note (3)): empty for every new chain.  ch1/ch2 are the
     * plain keys of the current model; its converged criterion is stored there. */
    memset(ws->hkey, 0, (size_t) COX_HCAP * sizeof(uint64_t));
    int hn = 0;
    uint64_t ch1;
    uint32_t ch2;
    coxhash(active, q, &ch1, &ch2);
    if (ok)
        coxhset(ws, ch1, ch2, 1, curic, &hn);

    /* key of the current model for the Rao-Blackwell model masses (see rbmt):
     * XOR of zkey over the included toggleable coordinates */
    /* cst: one-step state of the current model (coxstepb) -- 0 not built, 1 built,
     * -1 not available (singular information); rebuilt lazily after each accepted
     * move.  Used for additions on the untied fast path while the candidate fits
     * the fast-path capacity; otherwise additions are scored by coxfit (maxit = 1). */
    int cst = 0;

    uint64_t rkey = 0;
    if (rbm)
        for (a = 0; a < p1; a++)
            if (inc[a])
                rkey ^= zkey(a);

    /* exch = 1: the second stage of delayed acceptance (header note (4)); exbf and
     * exbp save the current and proposed coefficients around the reverse score of
     * an accepted removal.  R_Calloc, so exch = 1 is for the main thread only. */
    double *exbf = NULL;
    double *exbp = NULL;
    if (exch)
    {
        exbf = R_Calloc((size_t) 2 * (ptot > 0 ? ptot : 1), double);
        exbp = exbf + (ptot > 0 ? ptot : 1);
    }

    /* 2*len sweeps: first len are burn-in (discarded), second len recorded.
     * One sweep = p1 single-coordinate flip attempts. */
    int nsweep = 2 * len;
    for (int sw = 0; sw < nsweep; sw++)
    {
        /* perm = TRUE: visit each of the p1 toggleable coordinates exactly once
         * per sweep, in a fresh random order (Fisher-Yates), i.e. without
         * replacement.  perm = FALSE: the fixed 0..p1-1 systematic sweep. */
        if (perm)
        {
            for (int t = 0; t < p1; t++) ord[t] = t;
            for (int t = p1 - 1; t > 0; t--)
            {
                int u = (int) (UNIF(rng) * (t + 1));
                if (u > t) u = t;                 /* guard the UNIF==~1 edge */
                int tmp = ord[t];
                ord[t] = ord[u];
                ord[u] = tmp;
            }
        }
        int rec = (sw >= len);                 /* recorded sweep: RB terms */
        for (int step = 0; step < p1; step++)
        {
            int j = perm ? ord[step] : step;

            /* reject moves that would empty the model or exceed the size cap; the
             * blocked side is outside the support, so the full conditional of
             * coordinate j is its current value */
            int pnsel = nsel + (inc[j] ? -1 : 1);
            if (pnsel < 1 || pnsel > nvars)
            {
                if (rec && orb)
                    orb[j] += inc[j];
                if (rec && rbm)
                    rbmadd(rbm, rkey, 1.0);
                continue;
            }

            int drop = inc[j];
            int fastadd = 0;
            if (!drop && fsp && nsel > 0 && nsel + 1 <= ws->zcap)
            {
                if (cst == 0)
                {
                    int cq = 0;
                    for (a = 0; a < ptot; a++)
                    {
                        if (inc[a])
                        {
                            ws->cact[cq] = a;
                            cq++;
                        }
                    }
                    cst = coxstepb(status, pw, X, ws->cact, bfull, n, cq, order, fsp, ws) ? -1 : 1;
                }
                fastadd = (cst == 1);
            }
            inc[j] ^= 1;                       /* tentatively flip coordinate j */
            int pq;
            BUILD_ACTIVE(pq);

            /* Score the proposal (header note (4)): a removal by its converged
             * criterion, an addition by its one-step score.  Both are cached, the
             * one-step score under the (target, j) key. */
            double propic;
            uint64_t h1;
            uint32_t h2;
            coxhash(active, pq, &h1, &h2);
            uint64_t k1 = h1;
            uint32_t k2 = h2;
            if (!drop)
                coxhstep(h1, h2, j, &k1, &k2);
            int slot = coxhfind(ws, k1, k2);
            int hit = (slot >= 0);
            if (hit)
            {
                ok = ws->hok[slot];
                propic = ws->hic[slot];
            }
            else
            {
                if (fastadd)
                {
                    double m2pll;
                    ok = !coxstep1(time, status, pw, X, j, n, nsel, order, fsp, ws, &m2pll);
                    propic = ok ? coxicval(m2pll, pq, d, info, gamma, p0) : 0.0;
                }
                else
                {
                    propic = coxmodic(time, status, pw, X, active, n, pq, order, drop ? COX_MAXIT : 1, wq, wn, d, info, gamma, p0, b0, bprop, &ok, fsp);
                }
                coxhset(ws, k1, k2, ok, propic, &hn);
            }

            /* Rao-Blackwell terms from the first-stage score, before the accept
             * step, so they depend on gamma_-j only and not on the uniform draw */
            if (rec && (orb || rbm))
            {
                double cj = condin(curic, propic, ok, drop, k);
                if (orb)
                    orb[j] += cj;
                if (rbm)
                {
                    uint64_t hin = drop ? rkey : rkey ^ zkey(j);
                    uint64_t hout = drop ? rkey ^ zkey(j) : rkey;
                    if (cj > 0.0)
                        rbmadd(rbm, hin, cj);
                    if (cj < 1.0)
                        rbmadd(rbm, hout, 1.0 - cj);
                }
            }

            int accept = 0;
            if (ok)
            {
                double A = exp(k * (curic - propic));
                if (A > 1.0) A = 1.0;
                if (UNIF(rng) < A) accept = 1;
            }

            /* An accepted addition (one-step score) or cached proposal (no
             * coefficients in bprop) is refitted to convergence from the current
             * warm start, so the recorded criterion and the next warm start are
             * those of the maximum; a model whose converged fit fails is rejected. */
            if (accept && (!drop || hit))
            {
                int ok2;
                double apxic = propic;
                double exic = coxmodic(time, status, pw, X, active, n, pq, order, COX_MAXIT, wq, wn, d, info, gamma, p0, b0, bprop, &ok2, fsp);
                if (!ok2)
                {
                    accept = 0;
                }
                else
                {
                    propic = exic;
                    coxhset(ws, h1, h2, 1, exic, &hn);
                    /* exch: second stage for a one-step addition x -> y.  The
                     * reverse removal is scored exactly, so the ratio is
                     * min(f(y), f(x)) / min(f(x), f~(y)), f = exp(-k IC), which is
                     * >= 1 whenever the one-step IC is not below the exact one. */
                    if (exch && !drop)
                    {
                        double la = k * (fmax(curic, apxic) - fmax(curic, exic));
                        if (la < 0.0 && UNIF(rng) >= exp(la))
                            accept = 0;
                    }
                }
            }

            /* exch: second stage for a removal x -> y.  Its reverse, adding j back
             * to y, is scored by one Newton step from y's coefficients, so the ratio
             * is min(f(y), f~_y(x)) / min(f(y), f(x)).  The one-step score of x from
             * y is cached under the (x, j) key. */
            if (accept && exch && drop)
            {
                for (a = 0; a < ptot; a++) exbf[a] = bfull[a];
                for (int r2 = 0; r2 < pq; r2++) exbp[r2] = bprop[r2];
                COMMIT_BETA(pq);                  /* warm start = y's coefficients */
                inc[j] = 1;                       /* active = x */
                int xq;
                BUILD_ACTIVE(xq);
                uint64_t r1;
                uint32_t r2k;
                coxhstep(ch1, ch2, j, &r1, &r2k);
                int rslot = coxhfind(ws, r1, r2k);
                double rvic;
                int ok3;
                if (rslot >= 0)
                {
                    ok3 = ws->hok[rslot];
                    rvic = ws->hic[rslot];
                }
                else
                {
                    rvic = coxmodic(time, status, pw, X, active, n, xq, order, 1, wq, wn, d, info, gamma, p0, b0, bprop, &ok3, fsp);
                    coxhset(ws, r1, r2k, ok3, rvic, &hn);
                }
                if (!ok3)
                    rvic = R_PosInf;              /* y -> x never accepted */
                inc[j] = 0;                       /* active = y again */
                BUILD_ACTIVE(pq);
                for (a = 0; a < ptot; a++) bfull[a] = exbf[a];
                for (int r3 = 0; r3 < pq; r3++) bprop[r3] = exbp[r3];
                double la = k * (fmax(propic, curic) - fmax(propic, rvic));
                if (la < 0.0 && UNIF(rng) >= exp(la))
                    accept = 0;
            }

            if (accept)
            {
                curic = propic;
                nsel  = pnsel;
                ch1 = h1;
                ch2 = h2;
                cst = 0;                       /* the one-step state moved with it */
                if (rbm)
                    rkey ^= zkey(j);
                COMMIT_BETA(pq);
            }
            else
            {
                inc[j] ^= 1;                   /* reject: undo the flip */
            }
        }

        /* record the post-burn-in samples */
        if (sw >= len)
        {
            int row = sw - len;
            if (omat)
            {
                omat[row] = 1;           /* leading constant column */
                for (a = 0; a < ptot; a++)
                    omat[(a + 1) * len + row] = inc[a];
            }
            if (ofrq)
                for (a = 0; a < p1; a++) ofrq[a] += inc[a];
            if (oic)
                oic[row] = curic;
        }
    }

    if (ofrq)
        for (a = 0; a < p1; a++) ofrq[a] /= (double) len;
    if (orb)
        for (a = 0; a < p1; a++) orb[a] /= (double) len;

    #undef BUILD_ACTIVE
    #undef COMMIT_BETA
    if (exbf) R_Free(exbf);
    if (owned) cxwsfree(&wsl);
    return 0;
}
/*
 * cox_ibgs.c -- pure-C orchestration of the iterated block Gibbs sampler for the
 * Cox proportional-hazards model.  The Cox parallel of ibgs.c: same
 * screen -> select -> threshold structure, the same reproducible parallel block
 * screening, and the same final long run -- only the within-block/within-model
 * fit differs (Efron partial likelihood via runcoxgb instead of the GLM
 * rungibbs).  See glm.c for the full description of the algorithm.
 *
 * Two Cox-specific differences:
 *   - the survival response is the (time, status) pair, threaded through to every
 *     fit;
 *   - block sizes and the model-size cap are bounded by the number of EVENTS d
 *     (not the sample size n), because for the Cox partial likelihood d is the
 *     binding identifiability limit (a model with more coefficients than events
 *     is not estimable).
 */



/* ------------------------------------------------------------------ */
/* Helpers (Cox-specific block sizing/seeding; the freq/index ranking,  */
/* column gather, and per-search workspace are shared, from ibgs.h).    */
/* ------------------------------------------------------------------ */

/* Number of blocks = ceil(nS1 / block_size), block_size = min(H, d - nS2).
 * Bounded by the event count d (not n) so a block's Cox fit stays estimable. */
static int coxnblks(int nS1, int H, int d, int nS2)
{
    int bs = (H < d - nS2) ? H : (d - nS2);
    if (bs < 1) bs = 1;
    int h = (nS1 + bs - 1) / bs;
    return (h < 1) ? 1 : h;
}

/* Draw, serially from R's RNG, a block label per candidate and one seed per
 * block (fixed before any thread starts -> reproducible parallel screen). */
static void coxdrwbl(int nS1, int h, int *assign, uint64_t *seeds)
{
    for (int i = 0; i < nS1; i++)
    {
        int a = (int) (unif_rand() * h);
        assign[i] = (a >= h) ? h - 1 : a;
    }
    for (int b = 0; b < h; b++)
    {
        uint64_t hi = (uint64_t) (unif_rand() * 4294967296.0);
        uint64_t lo = (uint64_t) (unif_rand() * 4294967296.0);
        seeds[b] = (hi << 32) ^ lo ^ (0x9E3779B97F4A7C15ULL * (uint64_t) (b + 1));
    }
}

/*
 * One screening step: split the candidate columns S1 into `h` blocks and run a
 * within-block Cox Gibbs sampler in parallel; the fixed columns S2 are always
 * included.  Writes the marginal inclusion probability of every S1 column into
 * vfreq[] at its original column position.  Returns 0 on success, 1 on failure.
 */
static int coxscrbl(const double *time, const int *status, const double *X, const double *pw, int n, const int *S1, int nS1, const int *S2, int nS2, int h, int perm, int len, double k, double gamma, int p0, int info, int nthr, const int *assign, const uint64_t *seeds, double *vfreq)
{
    int *sz  = R_Calloc((size_t) (h > 0 ? h : 1), int);
    int *off = R_Calloc((size_t) (h + 1), int);
    int *pos = R_Calloc((size_t) (nS1 > 0 ? nS1 : 1), int);
    int *cur = R_Calloc((size_t) (h > 0 ? h : 1), int);

    for (int i = 0; i < nS1; i++) sz[assign[i]]++;
    off[0] = 0;
    for (int b = 0; b < h; b++)
    {
        off[b + 1] = off[b] + sz[b];
        cur[b]     = off[b];
    }
    for (int i = 0; i < nS1; i++) pos[cur[assign[i]]++] = i;

    /* size every per-thread workspace for the largest block (no intercept) */
    int maxpb = 0;
    for (int b = 0; b < h; b++) if (sz[b] > maxpb) maxpb = sz[b];
    int capt = maxpb + nS2;

    /* one reusable workspace per thread, allocated up front on the main thread
     * (R_Calloc is not thread-safe), so the parallel loop allocates nothing */
    int nws = nthr > 0 ? nthr : 1;
    #ifndef _OPENMP
    nws = 1;
    #endif
    cxwst *wsa = R_Calloc((size_t) nws, cxwst);
    for (int t = 0; t < nws; t++) cxwsallc(&wsa[t], capt, n, capt);

    int fail = 0;
    #ifdef _OPENMP
    #pragma omp parallel for num_threads(nthr) schedule(dynamic) shared(fail)
    #endif
    for (int b = 0; b < h; b++)
    {
        int pb = sz[b];
        if (pb <= 0) continue;

        #ifdef _OPENMP
        cxwst *ws = &wsa[omp_get_thread_num()];
        #else
        cxwst *ws = &wsa[0];
        #endif
        int    *bcols = ws->bcols;
        int    *s0    = ws->s0;
        double *fr    = ws->fr;
        double *Xb    = ws->Xb;

        for (int c = 0; c < pb; c++)
        {
            bcols[c] = S1[pos[off[b] + c]];
            s0[c]    = 0;
        }
        for (int c = 0; c < nS2; c++) bcols[pb + c] = S2[c];
        for (int c = 0; c < pb + nS2; c++)
            memcpy(Xb + (size_t) c * n, X + (size_t) bcols[c] * n, (size_t) n * sizeof(double));

        rngt rng;
        rngseed(&rng, seeds[b]);
        int rc = runcoxgb(time, status, Xb, pw, n, pb, nS2, s0, perm, len, k, gamma, p0, info, pb + nS2, &rng, NULL, fr, NULL, NULL, NULL, ws, 0);
        if (rc)
        {
            #ifdef _OPENMP
            #pragma omp atomic write
            #endif
            fail = 1;
        }
        else
        {
            for (int c = 0; c < pb; c++)
                vfreq[S1[pos[off[b] + c]]] = fr[c];
        }
    }

    for (int t = 0; t < nws; t++) cxwsfree(&wsa[t]);
    R_Free(wsa);
    R_Free(sz);
    R_Free(off);
    R_Free(pos);
    R_Free(cur);
    return fail;
}

/* ------------------------------------------------------------------ */
/* Public entry points.                                               */
/* ------------------------------------------------------------------ */

int coxgbsam(const double *time, const int *status, const double *X, const double *pw, int n, int p, int nvars, int perm, int len, double k, double gamma, int info, int *mbuf, double *sicbuf, double *vpbuf, double *rbbuf, rbmt *rbm, int exch)
{
    if (nvars < 1) nvars = 1;
    if (nvars > p) nvars = p;

    /* zeroed: the chain starts from the empty model (the Cox model has no intercept) */
    int *s0 = R_Calloc((size_t) p, int);

    int fail = runcoxgb(time, status, X, pw, n, p, 0, s0, perm, len, k, gamma, p, info, nvars, /*rng=*/NULL, mbuf, vpbuf, rbbuf, sicbuf, rbm, /*ws=*/NULL, exch);
    R_Free(s0);
    return fail;
}

int coxibgsel(const double *time, const int *status, const double *X, const double *pw, int n, int p, int niter, int H, int kapp, double tau, int perm, int len, double k, double gamma, int info, int nthr, int *xsout, int *psout, int *lfout)
{
    int p0 = p;

    /* event count: the effective sample size that bounds the block/model size */
    int d = 0;
    for (int i = 0; i < n; i++) d += (status[i] != 0);

    #ifdef _OPENMP
    if (nthr <= 0) nthr = omp_get_max_threads();
    #endif

    /* one per-search workspace, reused across every iteration and the final
     * screening (the long run that records the outputs is done by coxibgrun) */
    srwst ws;
    if (srwsallc(&ws, p, n)) return 1;
    int    *inS2   = ws.inS2;
    int    *S2     = ws.S2;
    int    *S1     = ws.S1;
    double *vfreq  = ws.vfreq;
    int    *assign = ws.assign;

    int nS2 = 0, fail = 0;

    /* ---- refinement iterations (screen -> select -> threshold) ---- */
    for (int iter = 1; iter < niter && !fail; iter++)
    {
        int nS1 = 0;
        for (int j = 0; j < p; j++) if (!inS2[j]) S1[nS1++] = j;

        int h = coxnblks(nS1, H, d, nS2);
        coxdrwbl(nS1, h, assign, ws.seeds);
        for (int j = 0; j < p; j++) vfreq[j] = 0.0;
        fail = coxscrbl(time, status, X, pw, n, S1, nS1, S2, nS2, h, perm, len, k, gamma, p0, info, nthr, assign, ws.seeds, vfreq);
        if (fail) break;

        int kk = (kapp < nS1) ? kapp : nS1;
        fit *arr = ws.arr;
        for (int i = 0; i < nS1; i++)
        {
            arr[i].v   = vfreq[S1[i]];
            arr[i].idx = S1[i];
        }
        qsort(arr, nS1, sizeof(fit), ficmpdsc);

        int ps = kk + nS2;
        int *xs = ws.xs;
        for (int i = 0; i < kk; i++)  xs[i] = arr[i].idx;
        for (int i = 0; i < nS2; i++) xs[kk + i] = S2[i];
        qsort(xs, ps, sizeof(int), intcmp);

        double *Xs = ws.Xs;
        int    *s0 = ws.s0;
        double *fr = ws.fr;
        gathcols(X, n, xs, ps, Xs);
        for (int i = 0; i < ps; i++) s0[i] = 0;
        fail = runcoxgb(time, status, Xs, pw, n, ps, 0, s0, perm, len, k, gamma, p0, info, ps, NULL, NULL, fr, NULL, NULL, NULL, NULL, 0);
        if (fail) break;

        /* THRESHOLD: rebuild S2 from the candidates with fr > tau.  If none
         * clears tau, keep only the most probable candidate (the first in column
         * order on ties; none if every probability is zero), so the next screen
         * conditions on the strongest signal without forcing the other
         * candidates into every block fit. */
        int cnt = 0;
        int top = 0;
        for (int i = 0; i < ps; i++)
        {
            if (fr[i] > tau) cnt++;
            if (fr[i] > fr[top]) top = i;
        }
        memset(inS2, 0, (size_t) p * sizeof(int));
        nS2 = 0;
        for (int i = 0; i < ps; i++)
        {
            if (cnt > 0 ? (fr[i] > tau) : (i == top && fr[i] > 0.0))
            {
                S2[nS2] = xs[i];
                inS2[xs[i]] = 1;
                nS2++;
            }
        }
    }

    /* ---- final screening + select: fix the converged candidate set ----
     * The long Gibbs run that records the R outputs is done by coxibgrun(), so
     * this kernel touches no R objects. */
    *lfout = 4 * len;
    int ps = 0;

    if (!fail)
    {
        int nS1 = 0;
        for (int j = 0; j < p; j++) if (!inS2[j]) S1[nS1++] = j;

        int h = coxnblks(nS1, H, d, nS2);
        coxdrwbl(nS1, h, assign, ws.seeds);
        for (int j = 0; j < p; j++) vfreq[j] = 0.0;
        fail = coxscrbl(time, status, X, pw, n, S1, nS1, S2, nS2, h, perm, len, k, gamma, p0, info, nthr, assign, ws.seeds, vfreq);

        if (!fail)
        {
            int kk = (kapp < nS1) ? kapp : nS1;
            ps = kk + nS2;
            fit  *arr = ws.arr;
            int  *xs  = xsout;   /* build the candidate set directly into the caller buffer (ps <= p) */
            for (int i = 0; i < nS1; i++)
            {
                arr[i].v   = vfreq[S1[i]];
                arr[i].idx = S1[i];
            }
            qsort(arr, nS1, sizeof(fit), ficmpdsc);
            for (int i = 0; i < kk; i++)  xs[i] = arr[i].idx;
            for (int i = 0; i < nS2; i++) xs[kk + i] = S2[i];
            qsort(xs, ps, sizeof(int), intcmp);
        }
    }

    srwsfree(&ws);

    *psout = ps;
    return fail;
}

/* Final long Cox Gibbs run (the fill phase behind the cox_ibgs_glm() .Call
 * wrapper).  Given the converged candidate columns xs (ps 0-based indices from
 * coxibgsel) it runs a length-lenf Cox Gibbs sampler over those columns and
 * writes the results straight into the caller's buffers -- no R/SEXP handling.
 *   xs    : the ps candidate columns (0-based), as returned by coxibgsel.
 *   ps    : number of candidate columns; lenf : recorded sweeps (= 4*len).
 *   omat  : OUTPUT int[lenf * (1+ps)] indicator matrix (column-major).
 *   oic   : OUTPUT double[lenf] per-sample information criterion.
 *   vprob : OUTPUT double[p] marginal inclusion prob over ALL p columns (zeroed
 *           here, then the ps selected positions are scattered in).
 *   sel   : OUTPUT int[ps] 1-based original indices of the candidate columns.
 * Allocates its gather/run scratch with R_Calloc/R_Free (main thread); returns 0
 * on success, 1 on a numerical failure. */
int coxibgrun(const double *time, const int *status, const double *X, const double *pw, int n, int p, const int *xs, int ps, int lenf, int perm, double k, double gamma, int info, int *omat, double *oic, double *vprob, int *sel)
{
    double *Xs = R_Calloc((size_t) n * ps, double);
    int    *s0 = R_Calloc((size_t) ps, int);   /* zeroed: the chain starts empty */
    double *fr = R_Calloc((size_t) ps, double);

    gathcols(X, n, xs, ps, Xs);
    int fail = runcoxgb(time, status, Xs, pw, n, ps, 0, s0, perm, lenf, k, gamma, p, info, ps, NULL, omat, fr, NULL, oic, NULL, NULL, 0);

    if (!fail)
    {
        for (int j = 0; j < p; j++) vprob[j] = 0.0;
        for (int i = 0; i < ps; i++)
        {
            vprob[xs[i]] = fr[i];
            sel[i]       = xs[i] + 1;
        }
    }

    R_Free(Xs);
    R_Free(s0);
    R_Free(fr);
    return fail;
}

/* coxcoef -- see ibgs.h for the full contract.  Builds the descending-time order
 * once (reusing tit/ticmpdsc, exactly as runcoxgb does) so coxfit()'s risk-set
 * sweep is a single linear pass, fits the q columns by Newton-Raphson, then zeros
 * the coefficients and *m2pll if the fit is singular or returns non-finite
 * values.  Scratch is R_Calloc/R_Free (main thread). */
void coxcoef(const double *time, const int *status, const double *pw, const double *X, int n, int q, double *bout, double *m2pll)
{
    *m2pll = 0.0;
    for (int a = 0; a < q; a++) bout[a] = 0.0;
    if (q < 1) return;

    int    *active = R_Calloc((size_t) q, int);
    int    *order  = R_Calloc((size_t) n, int);
    tit    *pairs  = R_Calloc((size_t) n, tit);
    double *wq = R_Calloc((size_t) 3 * q * q + 7 * q, double);
    double *wn = R_Calloc((size_t) 2 * n, double);

    for (int a = 0; a < q; a++) active[a] = a;
    for (int i = 0; i < n; i++)
    {
        pairs[i].t = time[i];
        pairs[i].idx = i;
    }
    qsort(pairs, n, sizeof(tit), ticmpdsc);
    for (int i = 0; i < n; i++) order[i] = pairs[i].idx;

    coxfit(time, status, pw, X, active, n, q, order, COX_MAXIT, wq, wn, m2pll, NULL, bout, NULL);

    /* a rank-deficient refit can yield non-finite coefficients; zero them so
     * predictions never see NaN. */
    for (int a = 0; a < q; a++)
    {
        if (!R_FINITE(bout[a]))
        {
            for (int c = 0; c < q; c++) bout[c] = 0.0;
            *m2pll = 0.0;
            break;
        }
    }

    R_Free(active);
    R_Free(order);
    R_Free(pairs);
    R_Free(wq);
    R_Free(wn);
}

/* Cox model-averaging summary: the cox.c parallel of glmsumm.  The Cox model has
 * no intercept, so coef is nr = p rows (the predictor at original column xs[c-1]
 * lands in row xs[c-1]) and the representative refit uses coxcoef.  omat/oic/xs
 * as in glmsumm; micout/frqout length nm_in.  Writes *nm models.  The recorded
 * sweeps are grouped by model with patgroups (shared from glm.c), as in glmsumm.
 * Main thread only (R_Calloc).  Returns 0. */
int coxsumm(const double *time, const int *status, const double *pw, const double *X, int n, int p, const int *xs, int ps, const int *omat, const double *oic, int lenf, int nm_in, double *coef, double *micout, double *frqout, int *nm)
{
    int nr = p;
    int cap = ps > 0 ? ps : 1;
    int *cnt = R_Calloc((size_t) nm_in, int);
    int *rep = R_Calloc((size_t) nm_in, int);
    int *act = R_Calloc((size_t) cap, int);
    double *Xact = R_Calloc((size_t) n * cap, double);
    double *bout = R_Calloc((size_t) cap, double);
    double m2pll = 0.0;
    /* group the recorded sweeps by model (inclusion pattern), so each model appears
     * once with all its visits and its smallest recorded criterion even when its
     * recorded criteria differ by the Newton tolerance */
    double *gic = R_Calloc((size_t) lenf, double);
    int *gcnt = R_Calloc((size_t) lenf, int);
    int *grep = R_Calloc((size_t) lenf, int);
    int ng = patgroups(omat, oic, lenf, ps, gic, gcnt, grep);
    *nm = ng < nm_in ? ng : nm_in;
    for (int g = 0; g < *nm; g++)
    {
        micout[g] = gic[g];
        cnt[g] = gcnt[g];
        rep[g] = grep[g];
    }
    R_Free(gic);
    R_Free(gcnt);
    R_Free(grep);
    int m = *nm;
    for (size_t t = 0; t < (size_t) nr * m; t++) coef[t] = 0.0;
    for (int i = 0; i < m; i++)
    {
        int q = 0;
        for (int c = 1; c <= ps; c++)
        {
            if (omat[(size_t) rep[i] + (size_t) c * lenf] == 1)
            {
                act[q] = xs[c - 1];
                q++;
            }
        }
        gathcols(X, n, act, q, Xact);
        coxcoef(time, status, pw, Xact, n, q, bout, &m2pll);
        for (int j = 0; j < q; j++)
            coef[(size_t) act[j] + (size_t) i * nr] = bout[j];
        frqout[i] = (double) cnt[i] / (double) lenf;
    }
    R_Free(cnt);
    R_Free(rep);
    R_Free(act);
    R_Free(Xact);
    R_Free(bout);
    return 0;
}
