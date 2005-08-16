/*	Copyright (C) 2000, 2001, 2002, 2003, 2005 Free Software Foundation, Inc.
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

#include "matrix/2d-array.h"
#include "matrix.h"

#include "learning.h"

#if 0
#define SCM_VALIDATE_F32_VECTOR_COPY(pos, v, h, e) \
  do { \
    SCM_ASSERT (scm_is_typed_array ((v), scm_sym_f32), (v), (pos), FUNC_NAME); \
    scm_array_get_handle

SCM_DEFINE (scm_f32_find_closest, "f32-find-closest", 2, 0, 0,
	    (SCM v, SCM vset),
	    "")
#define FUNC_NAME s_scm_f32_find_closest
{
  scm_t_array_handle h_v;
  scm_t_array_handle h_vset;
  double *e;
  double *set;
  SCM_VALIDATE_F32_VECTOR_COPY (1, v, h_v, e);
  SCM_VALIDATE_F32_2D_ARRAY_COPY (2, vset, h_vset, set);
  
  return SCM_UNSPECIFIED;
}
#undef FUNC_NAME
#endif
 
void
scm_init_math_learning (void *dummy)
{
#include "learning.x"
}
