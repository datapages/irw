/* dimensionality_polycor.c
 *
 * psych::polychoric() and psych::tetrachoric(), pair by pair, in C. Parallel
 * analysis needs the correlation matrix of a hundred shuffled copies of every
 * table, and psych takes about 10 ms per item pair. This follows psych 2.6.5
 * step for step (thresholds, handling of empty cells, the optimiser and its
 * tolerance) and is checked against it in dimensionality_pa_check.R.
 *
 * Built by dimensionality_helpers.R with R CMD SHLIB.
 */
#include <math.h>
#include <string.h>
#include <R.h>
#include <Rmath.h>
#include <R_ext/Rdynload.h>

#define MAXK 12
#define NODES 24
static double gx[NODES], gw[NODES]; static int ready = 0;

static void legendre(void) {           /* Gauss-Legendre nodes on (0, 1) */
  for (int i = 0; i < NODES; i++) {
    double z = cos(M_PI * (i + 0.75) / (NODES + 0.5)), pp = 1;
    for (int it = 0; it < 100; it++) {
      double p1 = 1, p2 = 0;
      for (int j = 0; j < NODES; j++) { double p3 = p2; p2 = p1; p1 = ((2.0*j+1)*z*p2 - j*p3)/(j+1); }
      pp = NODES * (z*p1 - p2) / (z*z - 1);
      double dz = p1/pp; z -= dz; if (fabs(dz) < 1e-15) break;
    }
    gx[i] = 0.5*(1+z); gw[i] = 1/((1-z*z)*pp*pp);
  }
  ready = 1;
}

typedef struct { int nr, nc; double rc[MAXK], cc[MAXK], pr[MAXK+1], pc[MAXK+1], tab[MAXK*MAXK]; int tetra; } pairdata;

/* minus log likelihood; P(X<h, Y<k) = Phi(h)Phi(k) + integral over the correlation */
static double nll(double rho, pairdata *d) {
  int nr = d->nr, nc = d->nc;
  double F[(MAXK+1)*(MAXK+1)], a = asin(rho), s[NODES], q[NODES];
  for (int g = 0; g < NODES; g++) { s[g] = sin(a*gx[g]); q[g] = 1/(2*(1-s[g]*s[g])); }
#define FF(i,j) F[(i)*(MAXK+1)+(j)]
  for (int i = 0; i <= nr; i++) for (int j = 0; j <= nc; j++) {
    double v;
    if (i == 0 || j == 0) v = 0;
    else if (i == nr) v = d->pc[j];
    else if (j == nc) v = d->pr[i];
    else {
      double h = d->rc[i-1], k = d->cc[j-1]; v = d->pr[i]*d->pc[j];
      if (R_FINITE(h) && R_FINITE(k)) {
        double ss = h*h + k*k, hk = 2*h*k, u = 0;
        for (int g = 0; g < NODES; g++) u += gw[g]*exp(-(ss - hk*s[g])*q[g]);
        v += u*a/(2*M_PI);
      }
    }
    FF(i,j) = v;
  }
  double L = 0;
  for (int i = 0; i < nr; i++) for (int j = 0; j < nc; j++) {
    double n = d->tab[i*MAXK+j]; if (n == 0) continue;
    double p = FF(i+1,j+1) - FF(i,j+1) - FF(i+1,j) + FF(i,j);
    if (p > 1e-300) L -= n*log(p); else if (d->tetra) return 1e300;
  }
  return L;
}

/* Brent's minimiser, as in stats::optimize() */
static double brent(double a, double b, pairdata *D, double tol) {
  const double c = (3 - sqrt(5.))*.5, eps = sqrt(DBL_EPSILON);
  double v = a + c*(b-a), w = v, x = v, d = 0, e = 0, fx = nll(x, D), fv = fx, fw = fx, tol3 = tol/3, u;
  for (;;) {
    double xm = (a+b)*.5, tol1 = eps*fabs(x) + tol3, t2 = tol1*2;
    if (fabs(x-xm) <= t2 - (b-a)*.5) break;
    double p = 0, q = 0, r = 0;
    if (fabs(e) > tol1) {
      r = (x-w)*(fx-fv); q = (x-v)*(fx-fw); p = (x-v)*q - (x-w)*r; q = (q-r)*2;
      if (q > 0) p = -p; else q = -q;
      r = e; e = d;
    }
    if (fabs(p) >= fabs(q*.5*r) || p <= q*(a-x) || p >= q*(b-x)) {
      if (x < xm) e = b-x; else e = a-x;
      d = c*e;
    } else { d = p/q; u = x+d; if (u-a < t2 || b-u < t2) { d = tol1; if (x >= xm) d = -d; } }
    if (fabs(d) >= tol1) u = x+d; else if (d > 0) u = x+tol1; else u = x-tol1;
    double fu = nll(u, D);
    if (fu <= fx) { if (u < x) b = x; else a = x; v = w; w = x; x = u; fv = fw; fw = fx; fx = fu; }
    else {
      if (u < x) a = u; else b = u;
      if (fu <= fw || w == x) { v = w; fv = fw; w = u; fw = fu; }
      else if (fu <= fv || v == x || v == w) { v = u; fv = fu; }
    }
  }
  return x;
}

/* x: n by p, categories 1..K, 0 = missing. tau: (K-1) by p thresholds.
 * global = 1: thresholds from each whole column, empty cells left alone.
 * global = 0: thresholds from each pair's own table, empty cells set to `correct`.
 * tetra  = 1: whole-column thresholds, but empty cells set to `correct`. */
void polycor(int *x, int *n, int *p, int *K, double *tau, int *global, int *tetra,
             double *correct, double *R) {
  if (!ready) legendre();
  int N = *n, P = *p, k = *K; pairdata D; int cnt[(MAXK+1)*(MAXK+1)];
  const double tol = pow(DBL_EPSILON, .25);
  for (int a = 0; a < P; a++) { R[a + (size_t)P*a] = 1; for (int b = 0; b < a; b++) {
    memset(cnt, 0, sizeof cnt);
    int *xa = x + (size_t)N*a, *xb = x + (size_t)N*b;
    for (int i = 0; i < N; i++) cnt[xa[i]*(MAXK+1) + xb[i]]++;
    int ri[MAXK], ci[MAXK], nr = 0, nc = 0; double tot = 0;
    for (int i = 1; i <= k; i++) { int s = 0; for (int j = 1; j <= k; j++) s += cnt[i*(MAXK+1)+j]; tot += s; if (s || *global || *tetra) ri[nr++] = i; }
    for (int j = 1; j <= k; j++) { int s = 0; for (int i = 1; i <= k; i++) s += cnt[i*(MAXK+1)+j]; if (s || *global || *tetra) ci[nc++] = j; }
    double rho = NA_REAL;
    if (nr >= 2 && nc >= 2) {
      double cor = *global ? 0 : *correct;
      for (int attempt = 0; attempt < 2; attempt++) {
        D.nr = nr; D.nc = nc; D.tetra = *tetra; int ok = 1;
        for (int i = 0; i < nr; i++) for (int j = 0; j < nc; j++) {
          double v = cnt[ri[i]*(MAXK+1)+ci[j]]; if (v == 0) v = cor; D.tab[i*MAXK+j] = v/tot; }
        double s = 0;
        for (int i = 0; i < nr-1; i++) {
          if (*global || *tetra) D.rc[i] = tau[i + (k-1)*a];
          else { for (int j = 0; j < nc; j++) s += D.tab[i*MAXK+j]; if (s > 1) ok = 0; else D.rc[i] = qnorm(s,0,1,1,0); } }
        s = 0;
        for (int j = 0; j < nc-1; j++) {
          if (*global || *tetra) D.cc[j] = tau[j + (k-1)*b];
          else { for (int i = 0; i < nr; i++) s += D.tab[i*MAXK+j]; if (s > 1) ok = 0; else D.cc[j] = qnorm(s,0,1,1,0); } }
        /* the correction can push a threshold past 1; psych then fails and asks for correct = 0 */
        if (!ok) { cor = 0; continue; }
        D.pr[0] = D.pc[0] = 0; D.pr[nr] = D.pc[nc] = 1;
        for (int i = 1; i < nr; i++) D.pr[i] = pnorm(D.rc[i-1],0,1,1,0);
        for (int j = 1; j < nc; j++) D.pc[j] = pnorm(D.cc[j-1],0,1,1,0);
        rho = brent(-1, 1, &D, tol); break;
      }
    }
    R[a + (size_t)P*b] = R[b + (size_t)P*a] = rho;
  }}
}

/* Shuffle the answered cells of each column, leaving the gaps where they are. */
void shuffle(int *x, int *n, int *p) {
  GetRNGstate();
  int N = *n; int *ix = (int *) R_alloc(N, sizeof(int));
  for (int c = 0; c < *p; c++) {
    int *y = x + (size_t)N*c, m = 0;
    for (int i = 0; i < N; i++) if (y[i]) ix[m++] = i;
    for (int i = m-1; i > 0; i--) { int j = (int) R_unif_index(i+1.0); int t = y[ix[i]]; y[ix[i]] = y[ix[j]]; y[ix[j]] = t; }
  }
  PutRNGstate();
}
