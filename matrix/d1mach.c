/* d1mach.f -- translated by f2c (version 20010821).
   You must link the resulting object file with the libraries:
	-lf2c -lm   (in that order)
*/

#include "f2c.h"

#include <stdio.h>

/* Table of constant values */

static integer c__1 = 1;

doublereal scm_c_d1mach(integer *i__)
{
    /* Initialized data */

    static logical init = FALSE_;

    /* Format strings */
    static char fmt_1999[] = "(\002 d1mach - i out of bounds\002,i10)";

    /* System generated locals */
    doublereal ret_val;

    /* Builtin functions */
    integer s_wsfe(cilist *), do_fio(integer *, char *, ftnlen), e_wsfe(void);

    /* Local variables */
    static doublereal dmach[5];
    extern /* Subroutine */ int scm_c_machar (doublereal *, doublereal *, 
	    doublereal *, doublereal *, doublereal *), scm_c_xstopx (char *, ftnlen)
	    ;

    /* Fortran I/O blocks */
    static cilist io___3 = { 0, 6, 0, fmt_1999, 0 };


    if (! init) {
	scm_c_machar (dmach, &dmach[1], &dmach[2], &dmach[3], &dmach[4]);
	init = TRUE_;
    }
    if (*i__ < 1 || *i__ > 5) {
	goto L999;
    }
    ret_val = dmach[*i__ - 1];
    return ret_val;
L999:
    fprintf (stderr, "d1mach.c:47:Internal error\n");
    /* s_wsfe(&io___3);
       do_fio(&c__1, (char *)&(*i__), (ftnlen)sizeof(integer));
       e_wsfe();
       scm_c_xstopx (" ", (ftnlen)1);
       ret_val = 0.;
       return ret_val; */
    abort ();
} /* d1mach_ */

