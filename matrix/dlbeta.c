/* dlbeta.f -- translated by f2c (version 20010821).
   You must link the resulting object file with the libraries:
	-lf2c -lm   (in that order)
*/

#include "f2c.h"

/* Table of constant values */

static integer c__1 = 1;
static integer c__2 = 2;

/* DECK DLBETA */
doublereal scm_c_dlbeta (doublereal *a, doublereal *b)
{
    /* Initialized data */

    static doublereal sq2pil = .91893853320467274178032973640562;

    /* System generated locals */
    doublereal ret_val, d__1;

    /* Builtin functions */
    double log(doublereal);

    /* Local variables */
    doublereal corr, p, q;
    extern doublereal scm_c_d9lgmc (doublereal *), scm_c_dgamma (doublereal *), scm_c_dlngam (
	    doublereal *), scm_c_dlnrel (doublereal *);
    extern /* Subroutine */ int scm_c_xermsg (char *, char *, char *, integer *, 
	    integer *, ftnlen, ftnlen, ftnlen);

/* ***BEGIN PROLOGUE  DLBETA */
/* ***PURPOSE  Compute the natural logarithm of the complete Beta */
/*            function. */
/* ***LIBRARY   SLATEC (FNLIB) */
/* ***CATEGORY  C7B */
/* ***TYPE      DOUBLE PRECISION (ALBETA-S, DLBETA-D, CLBETA-C) */
/* ***KEYWORDS  FNLIB, LOGARITHM OF THE COMPLETE BETA FUNCTION, */
/*             SPECIAL FUNCTIONS */
/* ***AUTHOR  Fullerton, W., (LANL) */
/* ***DESCRIPTION */

/* DLBETA(A,B) calculates the double precision natural logarithm of */
/* the complete beta function for double precision arguments */
/* A and B. */

/* ***REFERENCES  (NONE) */
/* ***ROUTINES CALLED  D9LGMC, DGAMMA, DLNGAM, DLNREL, XERMSG */
/* ***REVISION HISTORY  (YYMMDD) */
/*   770701  DATE WRITTEN */
/*   890531  Changed all specific intrinsics to generic.  (WRB) */
/*   890531  REVISION DATE from Version 3.2 */
/*   891214  Prologue converted to Version 4.0 format.  (BAB) */
/*   900315  CALLs to XERROR changed to CALLs to XERMSG.  (THJ) */
/*   900727  Added EXTERNAL statement.  (WRB) */
/* ***END PROLOGUE  DLBETA */
/* ***FIRST EXECUTABLE STATEMENT  DLBETA */
    p = min(*a,*b);
    q = max(*a,*b);

    if (p <= 0.) {
	scm_c_xermsg ("SLATEC", "DLBETA", "BOTH ARGUMENTS MUST BE GT ZERO", &c__1, &
		c__2, (ftnlen)6, (ftnlen)6, (ftnlen)30);
    }

    if (p >= 10.) {
	goto L30;
    }
    if (q >= 10.) {
	goto L20;
    }

/* P AND Q ARE SMALL. */

    d__1 = p + q;
    ret_val = log(scm_c_dgamma (&p) * (scm_c_dgamma (&q) / scm_c_dgamma (&d__1)));
    return ret_val;

/* P IS SMALL, BUT Q IS BIG. */

L20:
    d__1 = p + q;
    corr = scm_c_d9lgmc (&q) - scm_c_d9lgmc (&d__1);
    d__1 = -p / (p + q);
    ret_val = scm_c_dlngam (&p) + corr + p - p * log(p + q) + (q - .5) * scm_c_dlnrel (&
	    d__1);
    return ret_val;

/* P AND Q ARE BIG. */

L30:
    d__1 = p + q;
    corr = scm_c_d9lgmc (&p) + scm_c_d9lgmc (&q) - scm_c_d9lgmc (&d__1);
    d__1 = -p / (p + q);
    ret_val = log(q) * -.5 + sq2pil + corr + (p - .5) * log(p / (p + q)) + q *
	     scm_c_dlnrel (&d__1);
    return ret_val;

} /* dlbeta_ */

