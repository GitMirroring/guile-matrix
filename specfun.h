/* classes: h_files */

#ifndef SPECFUNH
#define SPECFUNH
/*	Copyright (C) 1998, 1999, 2000, 2001, 2002 Free Software Foundation, Inc.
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

extern SCM scm_erf (SCM x);
extern SCM scm_erfinv (SCM x);
extern double scm_c_poisson_pdf (double lambda, unsigned int m);
extern double scm_c_poisson_cdf (double lambda, unsigned int m);
extern unsigned int scm_c_poisson_inv (double lambda, double p);
extern SCM scm_poisson_pdf (SCM lambda, SCM m);
extern SCM scm_poisson_cdf (SCM lambda, SCM m);
extern SCM scm_poisson_inv (SCM lambda, SCM p);
extern double scm_c_binomial_pdf (unsigned int n, double p, unsigned int m);
extern double scm_c_binomial_cdf (unsigned int n, double p, unsigned int m);
extern unsigned int scm_c_binomial_inv (unsigned int n, double p, double x);
extern SCM scm_binomial_pdf (SCM n, SCM p, SCM m);
extern SCM scm_binomial_cdf (SCM n, SCM p, SCM m);
extern SCM scm_binomial_inv (SCM n, SCM p, SCM x);
extern void scm_init_math_specfun (void *);

#endif /* SPECFUNH */
