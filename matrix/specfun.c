/*	Copyright (C) 2000, 2001 Free Software Foundation, Inc.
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
 *
 * As a special exception, the Free Software Foundation gives permission
 * for additional uses of the text contained in its release of GUILE.
 *
 * The exception is that, if you link the GUILE library with other files
 * to produce an executable, this does not by itself cause the
 * resulting executable to be covered by the GNU General Public License.
 * Your use of that executable is in no way restricted on account of
 * linking the GUILE library code into it.
 *
 * This exception does not however invalidate any other reasons why
 * the executable file might be covered by the GNU General Public License.
 *
 * This exception applies only to the code released by the
 * Free Software Foundation under the name GUILE.  If you copy
 * code from other Free Software Foundation releases into a copy of
 * GUILE, as the General Public License permits, the exception does
 * not apply to the code that you add in this way.  To avoid misleading
 * anyone as to the status of such modified files, you must delete
 * this exception notice from them.
 *
 * If you write modifications of your own for GUILE, it is your choice
 * whether to permit this exception to apply to your modifications.
 * If you do not wish that, delete this exception notice.  */


#include <libguile.h>
#include <math.h>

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
  SCM_VALIDATE_NUMBER_COPY (1, x, y);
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
  SCM_VALIDATE_NUMBER_COPY (1, x, y);
  return scm_make_complex (erfinv (y), 0.0);
}
#undef FUNC_NAME

void
scm_init_specfun ()
{
  SCM specfun_module = scm_make_module (scm_read_0str ("(math specfun)"));
  SCM old_module = scm_set_current_module (specfun_module);
#include "specfun.x"
  scm_set_current_module (old_module);
}
