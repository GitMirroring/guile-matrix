/* d9lgic.f -- translated by f2c (version 20010821).
   You must link the resulting object file with the libraries:
	-lf2c -lm   (in that order)
*/

#include "f2c.h"

/* Table of constant values */

static integer c__3 = 3;
static integer c__1 = 1;
static integer c__2 = 2;

/* DECK D9LGIC */
doublereal scm_c_d9lgic (doublereal *a, doublereal *x, doublereal *alx)
{
    /* Initialized data */

    static doublereal eps = 0.;

    /* System generated locals */
    doublereal ret_val;

    /* Builtin functions */
    double log(doublereal);

    /* Local variables */
    integer k;
    doublereal p, r__, s, t;
    extern doublereal scm_c_d1mach (integer *);
    doublereal fk;
    extern /* Subroutine */ int scm_c_xermsg (char *, char *, char *, integer *, 
	    integer *, ftnlen, ftnlen, ftnlen);
    doublereal xma, xpa;

/* ***BEGIN PROLOGUE  D9LGIC */
/* ***SUBSIDIARY */
/* ***PURPOSE  Compute the log complementary incomplete Gamma function */
/*            for large X and for A .LE. X. */
/* ***LIBRARY   SLATEC (FNLIB) */
/* ***CATEGORY  C7E */
/* ***TYPE      DOUBLE PRECISION (R9LGIC-S, D9LGIC-D) */
/* ***KEYWORDS  COMPLEMENTARY INCOMPLETE GAMMA FUNCTION, FNLIB, LARGE X, */
/*             LOGARITHM, SPECIAL FUNCTIONS */
/* ***AUTHOR  Fullerton, W., (LANL) */
/* ***DESCRIPTION */

/* Compute the log complementary incomplete gamma function for large X */
/* and for A .LE. X. */

/* ***REFERENCES  (NONE) */
/* ***ROUTINES CALLED  D1MACH, XERMSG */
/* ***REVISION HISTORY  (YYMMDD) */
/*   770701  DATE WRITTEN */
/*   890531  Changed all specific intrinsics to generic.  (WRB) */
/*   890531  REVISION DATE from Version 3.2 */
/*   891214  Prologue converted to Version 4.0 format.  (BAB) */
/*   900315  CALLs to XERROR changed to CALLs to XERMSG.  (THJ) */
/*   900720  Routine changed from user-callable to subsidiary.  (WRB) */
/* ***END PROLOGUE  D9LGIC */
/* ***FIRST EXECUTABLE STATEMENT  D9LGIC */
    if (eps == 0.) {
	eps = .5 * scm_c_d1mach (&c__3);
    }

    xpa = *x + 1. - *a;
    xma = *x - 1. - *a;

    r__ = 0.;
    p = 1.;
    s = p;
    for (k = 1; k <= 300; ++k) {
	fk = (doublereal) k;
	t = fk * (*a - fk) * (r__ + 1.);
	r__ = -t / ((xma + fk * 2.) * (xpa + fk * 2.) + t);
	p = r__ * p;
	s += p;
	if (abs(p) < eps * s) {
	    goto L20;
	}
/* L10: */
    }
    scm_c_xermsg ("SLATEC", "D9LGIC", "NO CONVERGENCE IN 300 TERMS OF CONTINUED FR"
	    "ACTION", &c__1, &c__2, (ftnlen)6, (ftnlen)6, (ftnlen)49);

L20:
    ret_val = *a * *alx - *x + log(s / xpa);

    return ret_val;
} /* d9lgic_ */

