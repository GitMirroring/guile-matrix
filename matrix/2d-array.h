/* classes: h_files */

#ifndef _2DARRAYH
#define _2DARRAYH
/*	Copyright (C) 1998, 1999, 2000, 2001, 2002, 2003, 2005 Free Software Foundation, Inc.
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

#ifdef SCM_UVECTOR_BASE

typedef SCM scm_t_array_handle;

/* These two needed in scm_array_2d_as_1d */
#define SCM_I_ARRAY_BASE(a) SCM_ARRAY_BASE (a)
#define SCM_I_ARRAY_V(a) SCM_ARRAY_V(a)

#define scm_is_typed_array(a, sym) \
  (SCM_ARRAYP (a) && SCM_TYP7 (SCM_ARRAY_V (a)) == scm_tc7_dvect)

#define scm_array_get_handle(a, h) \
  do { \
    *(h) = (a); \
  } while (0)

#define scm_array_handle_rank(h) SCM_ARRAY_NDIM (*(h))
#define scm_array_handle_dims(h) SCM_ARRAY_DIMS (*(h))
#define scm_array_handle_release(h)

#define scm_i_make_ra(ndim, enclosedp) scm_make_ra (ndim)
#define scm_array_handle_f64_writable_elements(h) \
  ((double *) SCM_VELTS (SCM_ARRAY_V (*(h))) + SCM_ARRAY_BASE (*(h)))

#define SCM_VALIDATE_DARRAY(pos, a) \
  do { \
    SCM_ASSERT (SCM_ARRAYP (a) && SCM_TYP7 (SCM_ARRAY_V (a)) == scm_tc7_dvect,\
		a, pos, FUNC_NAME); \
  } while (0)

#else

#endif

#define SCM_VALIDATE_2D_DARRAY_GET(pos, a, h) \
  do { \
    SCM_ASSERT (scm_is_typed_array ((a), scm_sym_f64), a, pos, FUNC_NAME); \
    scm_array_get_handle (a, h); \
    SCM_ASSERT (scm_array_handle_rank (h) == 2, a, pos, FUNC_NAME); \
  } while (0)

#define SCM_VALIDATE_VECTORORARRAY(pos, a) \
  do { \
    SCM_ASSERT (SCM_VECTORP (a) \
		|| (SCM_ARRAYP (a) \
		    && SCM_TYP7 (SCM_ARRAY_V (a)) == scm_tc7_vector), \
		a, pos, FUNC_NAME); \
  } while (0)

#ifndef SCM_UVECTOR_BASE
extern SCM scm_sym_f64;
#endif

extern SCM scm_alloc_dvect (int len);
extern SCM scm_array_2d_make (SCM rows, SCM cols);
extern SCM scm_array_dim1 (SCM array);
extern SCM scm_array_dim2 (SCM array);
extern SCM scm_array_inc1 (SCM array);
extern SCM scm_array_inc2 (SCM array);
extern SCM scm_array_fop1 (SCM op, SCM array);
extern SCM scm_array_fop2 (SCM op, SCM array1, SCM array2, SCM name);
extern SCM scm_array_2d_as_1d (SCM array);
extern void scm_c_array_for_each_index (void (*fn) (void *, int, int),
					void *data,
					SCM x);
extern SCM scm_array_for_each_index (SCM proc, SCM x);
extern SCM scm_array_select_x (SCM source, SCM mask, SCM dest);
extern SCM scm_array_sum_scalar (SCM z, SCM x, SCM c);
extern SCM scm_array_difference_scalar (SCM z, SCM x, SCM c);
extern SCM scm_array_scalar_difference (SCM z, SCM c, SCM x);
extern SCM scm_array_product (SCM z, SCM x, SCM y);
extern SCM scm_array_product_scalar (SCM z, SCM x, SCM c);
extern SCM scm_array_quotient_scalar (SCM z, SCM x, SCM c);
extern SCM scm_array_scalar_quotient (SCM z, SCM c, SCM x);
extern SCM scm_array_max_scalar (SCM z, SCM x, SCM c);
extern SCM scm_array_min_scalar (SCM z, SCM x, SCM c);
extern SCM scm_array_elementwise_sum (SCM z, SCM x, SCM y);
extern SCM scm_array_elementwise_difference (SCM z, SCM x, SCM y);
extern SCM scm_array_elementwise_product (SCM z, SCM x, SCM y);
extern SCM scm_array_elementwise_quotient (SCM z, SCM x, SCM y);
extern SCM scm_array_max (SCM x);
extern SCM scm_array_min (SCM x);
extern SCM scm_array_dot (SCM x, SCM y);
extern SCM scm_array_add_outer_product_x (SCM z, SCM x, SCM y, SCM c);
extern SCM scm_array_lu (SCM a, SCM l, SCM u, SCM p);
extern SCM scm_array_solve (SCM l, SCM u, SCM p, SCM b, SCM x);
extern SCM scm_array_svd (SCM a, SCM s, SCM ut, SCM v);
extern SCM scm_sign (SCM sx);

extern void scm_init_math_matrix_2d_array (void *);

#endif /* _2DARRAYH */
