/* dgamr.f -- translated by f2c (version 20010821).
   You must link the resulting object file with the libraries:
	-lf2c -lm   (in that order)
*/

#include "f2c.h"

/* Table of constant values */

static integer c__1 = 1;

/* DECK DGAMR */
doublereal scm_c_dgamr (doublereal *x)
{
    /* System generated locals */
    doublereal ret_val;

    /* Builtin functions */
    double d_int(doublereal *), exp(doublereal);

    /* Local variables */
    doublereal alngx;
    integer irold;
    extern /* Subroutine */ int scm_c_xgetf (integer *);
    doublereal sgngx;
    extern /* Subroutine */ int scm_c_xsetf (integer *);
    extern doublereal scm_c_dgamma (doublereal *);
    extern /* Subroutine */ int scm_c_dlgams (doublereal *, doublereal *, 
	    doublereal *), scm_c_xerclr (void);

/* ***BEGIN PROLOGUE  DGAMR */
/* ***PURPOSE  Compute the reciprocal of the Gamma function. */
/* ***LIBRARY   SLATEC (FNLIB) */
/* ***CATEGORY  C7A */
/* ***TYPE      DOUBLE PRECISION (GAMR-S, DGAMR-D, CGAMR-C) */
/* ***KEYWORDS  FNLIB, RECIPROCAL GAMMA FUNCTION, SPECIAL FUNCTIONS */
/* ***AUTHOR  Fullerton, W., (LANL) */
/* ***DESCRIPTION */

/* DGAMR(X) calculates the double precision reciprocal of the */
/* complete Gamma function for double precision argument X. */

/* ***REFERENCES  (NONE) */
/* ***ROUTINES CALLED  DGAMMA, DLGAMS, XERCLR, XGETF, XSETF */
/* ***REVISION HISTORY  (YYMMDD) */
/*   770701  DATE WRITTEN */
/*   890531  Changed all specific intrinsics to generic.  (WRB) */
/*   890531  REVISION DATE from Version 3.2 */
/*   891214  Prologue converted to Version 4.0 format.  (BAB) */
/*   900727  Added EXTERNAL statement.  (WRB) */
/* ***END PROLOGUE  DGAMR */
/* ***FIRST EXECUTABLE STATEMENT  DGAMR */
    ret_val = 0.;
    if (*x <= 0. && d_int(x) == *x) {
	return ret_val;
    }

    scm_c_xgetf (&irold);
    scm_c_xsetf (&c__1);
    if (abs(*x) > 10.) {
	goto L10;
    }
    ret_val = 1. / scm_c_dgamma (x);
    scm_c_xerclr ();
    scm_c_xsetf (&irold);
    return ret_val;

L10:
    scm_c_dlgams (x, &alngx, &sgngx);
    scm_c_xerclr ();
    scm_c_xsetf (&irold);
    ret_val = sgngx * exp(-alngx);
    return ret_val;

} /* dgamr_ */

