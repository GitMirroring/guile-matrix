/*	Copyright (C) 2002 Free Software Foundation, Inc.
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

#include "constants.h"

SCM_VARIABLE_INIT (var_not_a_number, "not-a-number", scm_make_real (0.0 / 0.0));

SCM_VARIABLE_INIT (var_positive_infinity, "positive-infinity", scm_make_real (1.0 / 0.0));

SCM_VARIABLE_INIT (var_negative_infinity, "negative-infinity", scm_make_real (- 1.0 / 0.0));

SCM_VARIABLE_INIT (var_pi, "pi", scm_make_real (M_PI));

void
scm_init_math_constants (void *dummy)
{
#include "constants.x"
}
