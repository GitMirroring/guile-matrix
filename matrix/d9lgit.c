/* d9lgit.f -- translated by f2c (version 20010821).
   You must link the resulting object file with the libraries:
	-lf2c -lm   (in that order)
*/

#include "f2c.h"

/* Table of constant values */

static integer c__3 = 3;
static integer c__4 = 4;
static integer c__2 = 2;
static integer c__1 = 1;

/* DECK D9LGIT */
doublereal scm_c_d9lgit (doublereal *a, doublereal *x, doublereal *algap1)
{
    /* Initialized data */

    static logical first = TRUE_;

    /* System generated locals */
    doublereal ret_val;

    /* Builtin functions */
    double sqrt(doublereal), log(doublereal);

    /* Local variables */
    integer k;
    doublereal p, r__, s, t, hstar;
    static doublereal sqeps;
    extern doublereal scm_c_d1mach (integer *);
    doublereal fk, ax;
    extern /* Subroutine */ int scm_c_xermsg (char *, char *, char *, integer *, 
	    integer *, ftnlen, ftnlen, ftnlen);
    doublereal a1x;
    static doublereal eps;

/* ***BEGIN PROLOGUE  D9LGIT */
/* ***SUBSIDIARY */
/* ***PURPOSE  Compute the logarithm of Tricomi's incomplete Gamma */
/*            function with Perron's continued fraction for large X and */
/*            A .GE. X. */
/* ***LIBRARY   SLATEC (FNLIB) */
/* ***CATEGORY  C7E */
/* ***TYPE      DOUBLE PRECISION (R9LGIT-S, D9LGIT-D) */
/* ***KEYWORDS  FNLIB, INCOMPLETE GAMMA FUNCTION, LOGARITHM, */
/*             PERRON'S CONTINUED FRACTION, SPECIAL FUNCTIONS, TRICOMI */
/* ***AUTHOR  Fullerton, W., (LANL) */
/* ***DESCRIPTION */

/* Compute the log of Tricomi's incomplete gamma function with Perron's */
/* continued fraction for large X and for A .GE. X. */

/* ***REFERENCES  (NONE) */
/* ***ROUTINES CALLED  D1MACH, XERMSG */
/* ***REVISION HISTORY  (YYMMDD) */
/*   770701  DATE WRITTEN */
/*   890531  Changed all specific intrinsics to generic.  (WRB) */
/*   890531  REVISION DATE from Version 3.2 */
/*   891214  Prologue converted to Version 4.0 format.  (BAB) */
/*   900315  CALLs to XERROR changed to CALLs to XERMSG.  (THJ) */
/*   900720  Routine changed from user-callable to subsidiary.  (WRB) */
/* ***END PROLOGUE  D9LGIT */
/* ***FIRST EXECUTABLE STATEMENT  D9LGIT */
    if (first) {
	eps = scm_c_d1mach (&c__3) * .5;
	sqeps = sqrt(scm_c_d1mach (&c__4));
    }
    first = FALSE_;

    if (*x <= 0. || *a < *x) {
	scm_c_xermsg ("SLATEC", "D9LGIT", "X SHOULD BE GT 0.0 AND LE A", &c__2, &
		c__2, (ftnlen)6, (ftnlen)6, (ftnlen)27);
    }

    ax = *a + *x;
    a1x = ax + 1.;
    r__ = 0.;
    p = 1.;
    s = p;
    for (k = 1; k <= 200; ++k) {
	fk = (doublereal) k;
	t = (*a + fk) * *x * (r__ + 1.);
	r__ = t / ((ax + fk) * (a1x + fk) - t);
	p = r__ * p;
	s += p;
	if (abs(p) < eps * s) {
	    goto L30;
	}
/* L20: */
    }
    scm_c_xermsg ("SLATEC", "D9LGIT", "NO CONVERGENCE IN 200 TERMS OF CONTINUED FR"
	    "ACTION", &c__3, &c__2, (ftnlen)6, (ftnlen)6, (ftnlen)49);

L30:
    hstar = 1. - *x * s / a1x;
    if (hstar < sqeps) {
	scm_c_xermsg ("SLATEC", "D9LGIT", "RESULT LESS THAN HALF PRECISION", &c__1, 
		&c__1, (ftnlen)6, (ftnlen)6, (ftnlen)31);
    }

    ret_val = -(*x) - *algap1 - log(hstar);
    return ret_val;

} /* d9lgit_ */

