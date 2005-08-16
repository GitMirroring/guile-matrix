/* classes: h_files */

#ifndef MATRIXH
#define MATRIXH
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

#include "matrix/2d-array.h"

#define SCM_VALIDATE_F64_A2_TENSOR(pos, m) \
  do { \
    SCM_ASSERT (SCM_STRUCTP (m) && SCM_CLASS_OF (m) == scm_class_f64_array_matrix, \
		m, pos, FUNC_NAME); \
  } while (0)

#define SCM_VALIDATE_F64_ARRAY_MATRIX SCM_VALIDATE_F64_A2_TENSOR

typedef scm_t_array_handle scm_t_matrix_handle;

extern SCM scm_class_f64_array_matrix;

extern SCM scm_matrix_init (SCM matrix_class, SCM block_matrix_class);
extern double *scm_f64_array_matrix_elements (SCM m, scm_t_matrix_handle *h);
extern SCM scm_matrix_cache_level (SCM level);
extern SCM scm_matrix_cache_size (void);
extern SCM scm_matrix_cache_clear_x (void);
extern SCM scm_alloc_matrix (int bin, int size);
extern SCM scm_new_matrix_from_bin (int bin, int r, int c);
extern SCM scm_similar_matrix (SCM m);
extern int scm_compute_bin (int r, int c);
extern SCM scm_c_make_matrix (int r, int c);
extern SCM scm_make_f64_array_up_down_tensor (SCM rows, SCM cols);
extern SCM scm_array_to_matrix (SCM a);
extern SCM scm_f64_a2_tensor_sum_scalar (SCM x, SCM c);
extern SCM scm_f64_a2_tensor_difference_scalar (SCM x, SCM c);
extern SCM scm_f64_a2_tensor_scalar_difference (SCM c, SCM x);
extern SCM scm_f64_a2_tensor_product_scalar (SCM x, SCM c);
extern SCM scm_f64_a2_tensor_quotient_scalar (SCM x, SCM c);
extern SCM scm_f64_a2_tensor_scalar_quotient (SCM c, SCM x);
extern SCM scm_f64_a2_tensor_min_scalar (SCM x, SCM c);
extern SCM scm_f64_a2_tensor_max_scalar (SCM x, SCM c);
extern SCM scm_f64_a2_tensor_elementwise_sum (SCM x, SCM y);
extern SCM scm_f64_a2_tensor_elementwise_difference (SCM x, SCM y);
extern SCM scm_f64_a2_tensor_elementwise_product (SCM x, SCM y);
extern SCM scm_f64_a2_tensor_elementwise_quotient (SCM x, SCM y);
extern SCM scm_f64_a2_tensor_product (SCM x, SCM y);
extern SCM scm_f64_a2_tensor_min (SCM x);
extern SCM scm_f64_a2_tensor_max (SCM x);
extern SCM scm_matrix_up (SCM args);
extern SCM scm_matrix_down (SCM args);

extern void scm_init_math_matrix (void *);

#endif /* MATRIXH */
