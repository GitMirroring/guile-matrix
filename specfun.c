/*	Copyright (C) 2000, 2001, 2002, 2003 Free Software Foundation, Inc.
 * 
 * This program is free software; you can redistribute it and/or modify
 * it under the terms of the GNU General Public License as published by
 * the Free Software Foundation; either version 2, or (at your option)
 * any later version.
 * 
 * This program is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 * GNU General Public License for more details.
 * 
 * You should have received a copy of the GNU General Public License
 * along with this software; see the file COPYING.  If not, write to
 * the Free Software Foundation, Inc., 59 Temple Place, Suite 330,
 * Boston, MA 02111-1307 USA
 */


#include <libguile.h>
#include <math.h>

#include "config.h"
#include "compat.h"

#include "specfun.h"

#define MAXIT 100
#define EPS 2.2204e-16
#define TOL EPS
#define NAN (0.0/0.0)
#define INFINITY (1.0/0.0)
#define HALF_SQRT_PI 0.88622692545275800
#define SIGN(X) (x < 0.0 ? -1.0 : 1.0)

SCM_DEFINE (scm_erf, "erf", 1, 0, 0,
	    (SCM x),
	    "")
#define FUNC_NAME s_scm_erf
{
  double y;
  SCM_VALIDATE_DOUBLE_COPY (1, x, y);
  return scm_make_complex (erf (y), 0.0);
}
#undef FUNC_NAME

static double
erfinv (double x)
{
  int iterations = 0;
  double z_old, z_new, a, b;
  if (x < -1.0 || x > 1.0)
    return NAN;
  else if (x == -1.0)
    return -INFINITY;
  else if (x == 1.0)
    return INFINITY;
  z_old = 1.0;
  z_new = sqrt (- log (1 - fabs (x))) * SIGN (x);
  while ((a = fabs (erf (z_new) - x)) > (b = TOL * fabs (x)))
    {
      z_old = z_new;
      z_new = z_old - (erf (z_old) - x) * exp (z_old * z_old) * HALF_SQRT_PI;
      if (++iterations > MAXIT)
	{
	  scm_misc_error ("erfinv", "iteration limit exceeded", SCM_EOL);
	  break;
	}
    }
  return z_new;
}

SCM_DEFINE (scm_erfinv, "erfinv", 1, 0, 0,
	    (SCM x),
	    "")
#define FUNC_NAME s_scm_erfinv
{
  double y;
  SCM_VALIDATE_DOUBLE_COPY (1, x, y);
  return scm_make_complex (erfinv (y), 0.0);
}
#undef FUNC_NAME

double
scm_c_poisson_pdf (double lambda, unsigned int m)
{
  double p = exp (-lambda);
  int k;
  for (k = 1; k <= m; ++k)
    {
      p *= lambda / k;
    }
  return p;
}

SCM_DEFINE (scm_poisson_pdf, "poisson-pdf", 2, 0, 0,
	    (SCM lambda, SCM m),
	    "")
#define FUNC_NAME s_scm_poisson_pdf
{
  double l;
  int n;
  SCM_VALIDATE_DOUBLE_COPY (1, lambda, l);
  SCM_ASSERT_RANGE (1, lambda, 0.0 <= l);
  SCM_VALIDATE_INUM_MIN_COPY (2, m, 0, n);
  return scm_make_real (scm_c_poisson_pdf (l, n));
}
#undef FUNC_NAME

double
scm_c_poisson_cdf (double lambda, unsigned int m)
{
  double p = exp (-lambda);
  double s = p;
  int k;
  for (k = 1; k <= m; ++k)
    {
      p *= lambda / k;
      s += p;
    }
  return s;
}

SCM_DEFINE (scm_poisson_cdf, "poisson-cdf", 2, 0, 0,
	    (SCM lambda, SCM m),
	    "")
#define FUNC_NAME s_scm_poisson_cdf
{
  double l;
  int n;
  SCM_VALIDATE_DOUBLE_COPY (1, lambda, l);
  SCM_ASSERT_RANGE (1, lambda, 0.0 <= l);
  SCM_VALIDATE_INUM_MIN_COPY (2, m, 0, n);
  return scm_make_real (scm_c_poisson_cdf (l, n));
}
#undef FUNC_NAME

unsigned int
scm_c_poisson_inv (double lambda, double x)
{
  double p = exp (-lambda);
  double s = p;
  int k = 1;
  while (x > s)
    {
      SCM_TICK;
      p *= lambda / k;
      s += p;
      ++k;
    }
  return k - 1;
}

SCM_DEFINE (scm_poisson_inv, "poisson-inv", 2, 0, 0,
	    (SCM lambda, SCM p),
	    "")
#define FUNC_NAME s_scm_poisson_inv
{
  double l, s;
  SCM_VALIDATE_DOUBLE_COPY (1, lambda, l);
  SCM_VALIDATE_DOUBLE_COPY (2, p, s);
  SCM_ASSERT_RANGE (2, p, 0.0 <= s && s <= 1.0);
  return SCM_MAKINUM (scm_c_poisson_inv (l, s));
}
#undef FUNC_NAME

double
scm_c_binomial_pdf (unsigned int n, double p, unsigned int m)
{
  double q = 1 - p;
  double f = pow (q, n);
  if (m > 0)
    {
      int k;
      double c = p / q;
      for (k = 0; k < m; ++k)
	{
	  f *= c * (n - k) / (k + 1);
	}
    }
  return f;
}

SCM_DEFINE (scm_binomial_pdf, "binomial-pdf", 3, 0, 0,
	    (SCM sn, SCM sp, SCM sm),
	    "")
#define FUNC_NAME s_scm_binomial_pdf
{
  int n;
  double p;
  int m;
  SCM_VALIDATE_INUM_MIN_COPY (1, sn, 0, n);
  SCM_VALIDATE_DOUBLE_COPY (2, sp, p);
  SCM_ASSERT_RANGE (2, sp, 0.0 <= p && p <= 1.0);
  SCM_VALIDATE_INUM_MIN_COPY (3, sm, 0, m);
  return scm_make_real (scm_c_binomial_pdf (n, p, m));
}
#undef FUNC_NAME

double
scm_c_binomial_cdf (unsigned int n, double p, unsigned int m)
{
  double q = 1 - p;
  double f = pow (q, n);
  double s = f;
  if (m > 0)
    {
      int k;
      double c = p / q;
      for (k = 0; k < m; ++k)
	{
	  f *= c * (n - k) / (k + 1);
	  s += f;
	}
    }
  return s;
}

SCM_DEFINE (scm_binomial_cdf, "binomial-cdf", 3, 0, 0,
	    (SCM sn, SCM sp, SCM sm),
	    "")
#define FUNC_NAME s_scm_binomial_cdf
{
  int n;
  double p;
  int m;
  SCM_VALIDATE_INUM_MIN_COPY (1, sn, 0, n);
  SCM_VALIDATE_DOUBLE_COPY (2, sp, p);
  SCM_ASSERT_RANGE (2, sp, 0.0 <= p && p <= 1.0);
  SCM_VALIDATE_INUM_MIN_COPY (3, sm, 0, m);
  return scm_make_real (scm_c_binomial_cdf (n, p, m));
}
#undef FUNC_NAME

unsigned int
scm_c_binomial_inv (unsigned int n, double p, double x)
{
  double q = 1 - p;
  double c = p / q;
  double f = pow (q, n);
  double s = f;
  int k = 0;
  while (x > s)
    {
      SCM_TICK;
      f *= c * (n - k) / (k + 1);
      s += f;
      ++k;
    }
  return k;
}

SCM_DEFINE (scm_binomial_inv, "binomial-inv", 3, 0, 0,
	    (SCM sn, SCM sp, SCM sx),
	    "")
#define FUNC_NAME s_scm_binomial_inv
{
  int n;
  double p;
  double x;
  SCM_VALIDATE_INUM_MIN_COPY (1, sn, 0, n);
  SCM_VALIDATE_DOUBLE_COPY (2, sp, p);
  SCM_ASSERT_RANGE (2, sp, 0.0 <= p && p <= 1.0);
  SCM_VALIDATE_DOUBLE_COPY (3, sx, x);
  SCM_ASSERT_RANGE (2, sx, 0.0 <= x && x <= 1.0);
  return SCM_MAKINUM (scm_c_binomial_inv (n, p, x));
}
#undef FUNC_NAME

extern double scm_c_dlgams (double *x, double *res, double *sgn);

SCM_DEFINE (scm_lgamma, "lgamma", 1, 0, 0,
	    (SCM sx),
	    "")
#define FUNC_NAME s_scm_lgamma
{
  double x, res, sgn;
  SCM_VALIDATE_DOUBLE_COPY (1, sx, x);
  scm_c_dlgams (&x, &res, &sgn);
  return scm_make_real (res);
}
#undef FUNC_NAME

extern double scm_c_dgamma (double *x);

SCM_DEFINE (scm_gamma, "gamma", 1, 0, 0,
	    (SCM sx),
	    "")
#define FUNC_NAME s_scm_gamma
{
  double x;
  SCM_VALIDATE_DOUBLE_COPY (1, sx, x);
  return scm_make_real (scm_c_dgamma (&x));
}
#undef FUNC_NAME

extern double scm_c_dgamit (double *a, double *x);

static double
gammainc (double x, double a)
{
  if (x == 0.0)
    return 0.0;
  else
    return exp (a * log (x) + log (scm_c_dgamit (&a, &x)));
}

SCM_DEFINE (scm_gammainc, "gammainc", 2, 0, 0,
	    (SCM sx, SCM sa),
	    "gammainc (X, A)\n"
	    "Computes the incomplete gamma function,\n"
	    "\n"
	    "                                      x\n"
	    "                            1        /\n"
	    "      gammainc (x, a) = ---------    | exp (-t) t^(a-1) dt\n"
	    "                        gamma (a)    /\n"
	    "                                  t=0\n"
	    "\n"
	    "If A is scalar, then `gammainc (X, A)' is returned for each\n"
	    "element of X and vice versa.\n"
	    "\n"
	    "If neither X nor A is scalar, the sizes of X and A must agree, and\n"
	    "GAMMAINC is applied element-by-element.\n")
#define FUNC_NAME s_scm_gammainc
{
  double x, a;
  SCM_VALIDATE_DOUBLE_COPY (1, sx, x);
  SCM_VALIDATE_DOUBLE_COPY (2, sa, a);
  return scm_make_real (gammainc (x, a));
}
#undef FUNC_NAME

extern double scm_c_dbetai (double *x, double *p, double *q);

SCM_DEFINE (scm_betainc, "betainc", 3, 0, 0,
	    (SCM sx, SCM sa, SCM sb),
	    "")
#define FUNC_NAME s_scm_betainc
{
  double x, a, b;
  SCM_VALIDATE_DOUBLE_COPY (1, sx, x);
  SCM_VALIDATE_DOUBLE_COPY (2, sa, a);
  SCM_VALIDATE_DOUBLE_COPY (3, sb, b);
  return scm_make_real (scm_c_dbetai (&x, &a, &b));
}
#undef FUNC_NAME

SCM_DEFINE (scm_t_cdf, "t-cdf", 2, 0, 0,
	    (SCM sf, SCM sx),
	    "")
#define FUNC_NAME s_scm_t_cdf
{
  int f;
  double x;
  double pin;
  static double qin = 1.0 / 2.0;
  SCM_VALIDATE_INUM_MIN_COPY (1, sf, 0, f);
  SCM_VALIDATE_DOUBLE_COPY (2, sx, x);
  x = 1.0 / (1.0 + x * x / f);
  pin = f / 2.0;
  return scm_make_real (1.0 - scm_c_dbetai (&x, &pin, &qin) / 2.0);
}
#undef FUNC_NAME

void
scm_init_math_specfun (void *dummy)
{
#include "specfun.x"
}
