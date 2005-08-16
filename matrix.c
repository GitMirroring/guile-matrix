/*	Copyright (C) 2000, 2001, 2002, 2003, 2004, 2005 Free Software Foundation, Inc.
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


#include "config.h"

#ifdef HAVE_LIBGUILE_GOOPS_H
#include <libguile/goops.h>
#else
#include <goops.h>
#endif

#include "matrix.h"

#include "compat.h"

#define MIN_BINSIZE 4

#define SCM_MATRIX_ARRAY(m) SCM_PACK (SCM_STRUCT_DATA (m)[0])
#define SCM_MATRIX_NEXT(m) SCM_PACK (SCM_STRUCT_DATA (m)[1])
#define SCM_MATRIX_NEXT_LOC(m) ((SCM *) SCM_STRUCT_DATA (m) + 1)
#define SCM_MATRIX_BIN(m) ((int) SCM_STRUCT_DATA (m)[2])
#define SCM_SET_MATRIX_ARRAY(m, x) (SCM_STRUCT_DATA (m)[0] = SCM_UNPACK (x))
#define SCM_SET_MATRIX_NEXT(m, x) (SCM_STRUCT_DATA (m)[1] = SCM_UNPACK (x))
#define SCM_SET_MATRIX_BIN(m, x) (SCM_STRUCT_DATA (m)[2] = (scm_t_bits) (x))

#define SCM_MATRIX_BASE(m) SCM_ARRAY_BASE (SCM_MATRIX_ARRAY (m))
#define SCM_MATRIX_DIM1(m) (SCM_ARRAY_DIMS (SCM_MATRIX_ARRAY (m))[0].ubnd + 1)
#define SCM_MATRIX_DIM2(m) (SCM_ARRAY_DIMS (SCM_MATRIX_ARRAY (m))[1].ubnd + 1)
#define SCM_SET_MATRIX_BASE(m, b) (SCM_I_ARRAY_BASE (SCM_MATRIX_ARRAY (m)) = (b))
#define SCM_SET_MATRIX_DIMS(m, r, c)				\
  do								\
    {								\
      scm_t_array_dim *d = SCM_ARRAY_DIMS (SCM_MATRIX_ARRAY (m)); \
      int _cols = (c);						\
      int _inc = _cols ? _cols : 1;				\
      d[0].lbnd = 0;						\
      d[0].ubnd = (r) - 1;					\
      d[0].inc = _inc;						\
      d[1].lbnd = 0;						\
      d[1].ubnd = _cols - 1;					\
      d[1].inc = 1;						\
    }								\
  while (0)

double *
scm_f64_array_matrix_elements (SCM m, scm_t_matrix_handle *h)
{
  scm_array_get_handle (SCM_MATRIX_ARRAY (m), h);
  return scm_array_handle_f64_writable_elements (h);
}

#define scm_matrix_handle_release scm_array_handle_release

static SCM make_var;

SCM scm_class_f64_array_matrix;
static SCM scm_class_block_matrix;

static SCM matrix_cache;
static SCM matrices;
#ifdef HAVE_PTHREAD_MUTEX_LOCK
static pthread_mutex_t matrix_cache_mutex = PTHREAD_MUTEX_INITIALIZER;
#endif

static int logtab[256];

int cache_level = 1;

SCM_DEFINE (scm_matrix_cache_level, "matrix-cache-level", 0, 1, 0,
	    (SCM level),
	    "")
#define FUNC_NAME s_scm_matrix_cache_level
{
  if (SCM_UNBNDP (level))
    return SCM_MAKINUM (cache_level);
  else
    {
      int old = cache_level;
      SCM_VALIDATE_INUM_COPY (1, level, cache_level);
      if (cache_level == 0)
	scm_matrix_cache_clear_x ();
      return SCM_MAKINUM (old);
    }
}
#undef FUNC_NAME

SCM_DEFINE (scm_matrix_cache_size, "matrix-cache-size", 0, 0, 0,
	    (),
	    "")
#define FUNC_NAME s_scm_matrix_cache_size
{
  int i, n;
  long size = 0;
#ifdef HAVE_PTHREAD_MUTEX_LOCK
  pthread_mutex_lock (&matrix_cache_mutex);
#endif
  n = SCM_VECTOR_LENGTH (matrix_cache);
  for (i = 0; i < n; ++i)
    {
      SCM m = SCM_VELTS (matrix_cache)[i];
      int k = 0;
      for (; !SCM_NULLP (m); m = SCM_MATRIX_NEXT (m))
	++k;
      size += k * (1 << (i + MIN_BINSIZE));
    }
#ifdef HAVE_PTHREAD_MUTEX_LOCK
  pthread_mutex_unlock (&matrix_cache_mutex);
#endif
  return SCM_MAKINUM (size);
}
#undef FUNC_NAME

static void
clear_matrix_cache (SCM cache)
{
  int i, n = SCM_VECTOR_LENGTH (cache);
  for (i = 0; i < n; ++i)
    SCM_WRITABLE_VELTS (cache)[i] = SCM_EOL;
}

SCM_DEFINE (scm_matrix_cache_clear_x, "matrix-cache-clear!", 0, 0, 0,
	    (),
	    "")
#define FUNC_NAME s_scm_matrix_cache_clear_x
{
#ifdef HAVE_PTHREAD_MUTEX_LOCK
  pthread_mutex_lock (&matrix_cache_mutex);
#endif
  clear_matrix_cache (matrix_cache);
  matrices = SCM_EOL;
#ifdef HAVE_PTHREAD_MUTEX_LOCK
  pthread_mutex_unlock (&matrix_cache_mutex);
#endif
  return SCM_UNSPECIFIED;
}
#undef FUNC_NAME

static void
mark_matrix_cache (SCM cache)
{
  int i, n = SCM_VECTOR_LENGTH (cache);
  for (i = 0; i < n; ++i)
    {
      SCM m = SCM_VELTS (cache)[i];
      for (; !SCM_NULLP (m); m = SCM_MATRIX_NEXT (m))
	scm_gc_mark (m);
    }
}

static void *
scan_matrices (void *dummy1, void *dummy2, void *dummy3)
{
  if (cache_level != 0)
    {
      SCM *loc = &matrices;
      SCM next = *loc;
      if (cache_level == 1)
	/* Only cache matrices collected during this GC */
	clear_matrix_cache (matrix_cache);
      /* skipping */
      while (SCM_NNULLP (next))
	{
	  if (!SCM_GCMARKP (next))
	    goto free;
	skip:
	  loc = SCM_MATRIX_NEXT_LOC (next);
          next = *loc;
	}
      goto exit;
      /* freeing */
      while (SCM_NNULLP (next))
	{
	  if (SCM_GCMARKP (next))
	    {
	      *loc = next;
	      goto skip;
	    }
	free:
	  {
	    SCM m = next;
	    int bin = SCM_MATRIX_BIN (m);
	    next = SCM_MATRIX_NEXT (next);
	    SCM_SET_MATRIX_NEXT (m, SCM_VELTS (matrix_cache)[bin]);
	    SCM_WRITABLE_VELTS (matrix_cache)[bin] = m;
	  }
	}
      *loc = SCM_EOL;
    exit:
      if (cache_level == 1)
	matrices = SCM_EOL;
      mark_matrix_cache (matrix_cache);
    }
  return 0;
}

SCM_DEFINE (scm_matrix_init, "matrix:init", 2, 0, 0,
	    (SCM m, SCM b),
	    "")
#define FUNC_NAME s_scm_matrix_init
{
  scm_class_f64_array_matrix = m;
  scm_class_block_matrix = b;
  return SCM_UNSPECIFIED;
}
#undef FUNC_NAME

SCM_KEYWORD (k_array, "array");

SCM
scm_alloc_matrix (int bin, int len)
{
  SCM res;
  res = scm_call_3 (SCM_VARIABLE_REF (make_var),
		    scm_class_f64_array_matrix,
		    k_array,
		    scm_array_2d_make (SCM_MAKINUM (len),
				       SCM_MAKINUM (1)));
  SCM_SET_MATRIX_BIN (res, bin);
  return res;
}

SCM
scm_new_matrix_from_bin (int bin, int r, int c)
{
  SCM m;
  if (cache_level == 0)
    m = scm_alloc_matrix (-1, r * c);
  else
    {
#ifdef HAVE_PTHREAD_MUTEX_LOCK
      pthread_mutex_lock (&matrix_cache_mutex);
#endif
      if (SCM_IMP (SCM_VELTS (matrix_cache)[bin]))
	m = scm_alloc_matrix (bin, 1 << (bin + MIN_BINSIZE));
      else
	{
	  m = SCM_VELTS (matrix_cache)[bin];
	  SCM_WRITABLE_VELTS (matrix_cache)[bin] =
	    SCM_MATRIX_NEXT (SCM_VELTS (matrix_cache)[bin]);
	}
      SCM_SET_MATRIX_NEXT (m, matrices);
      matrices = m;
#ifdef HAVE_PTHREAD_MUTEX_LOCK
      pthread_mutex_unlock (&matrix_cache_mutex);
#endif
    }
  SCM_SET_MATRIX_BASE (m, 0);
  SCM_SET_MATRIX_DIMS (m, r, c);
  return m;
}

SCM
scm_similar_matrix (SCM orig)
{
  if (SCM_MATRIX_BIN (orig) < 0)
    return scm_c_make_matrix (SCM_MATRIX_DIM1 (orig), SCM_MATRIX_DIM2 (orig));
  else
    return scm_new_matrix_from_bin (SCM_MATRIX_BIN (orig),
				    SCM_MATRIX_DIM1 (orig),
				    SCM_MATRIX_DIM2 (orig));
}

int
scm_compute_bin (int rows, int cols)
{
  int size = rows * cols;
  int n = size - 1;
  int nrest = n;
  int logsize = 0;
  if (n >= 0)
    {
      nrest >>= 8;
      while (nrest)
	{
	  logsize += 8;
	  n = nrest;
	  nrest >>= 8;
	}
      logsize += logtab[n & 0xff];
    }
  return logsize <= MIN_BINSIZE ? 0 : logsize - MIN_BINSIZE;
}

SCM
scm_c_make_matrix (int rows, int cols)
{
  int bin = scm_compute_bin (rows, cols);
  if (bin >= SCM_VECTOR_LENGTH (matrix_cache))
    {
      int i, old_length;
      SCM new_cache;
#ifdef HAVE_PTHREAD_MUTEX_LOCK
      pthread_mutex_lock (&matrix_cache_mutex);
#endif
      old_length = SCM_VECTOR_LENGTH (matrix_cache);
      new_cache = scm_c_make_vector (bin + 1, SCM_EOL);
      for (i = 0; i < old_length; ++i)
	SCM_WRITABLE_VELTS (new_cache)[i] = SCM_VELTS (matrix_cache)[i];
      matrix_cache = new_cache;
#ifdef HAVE_PTHREAD_MUTEX_LOCK
      pthread_mutex_unlock (&matrix_cache_mutex);
#endif
    }
  return scm_new_matrix_from_bin (bin, rows, cols);
}

SCM_DEFINE (scm_make_f64_array_up_down_tensor, "make-f64-array-up-down-tensor", 2, 0, 0,
	    (SCM rows, SCM cols),
	    "")
#define FUNC_NAME s_scm_make_f64_array_up_down_tensor
{
  SCM_VALIDATE_INUM (1, rows);
  SCM_VALIDATE_INUM (2, cols);
  return scm_c_make_matrix (SCM_INUM (rows), SCM_INUM (cols));
}
#undef FUNC_NAME

SCM_DEFINE (scm_array_to_matrix, "array->matrix", 1, 0, 0,
	    (SCM a),
	    "")
#define FUNC_NAME s_scm_array_to_matrix
{
  SCM m;
#ifdef SCM_UVECTOR_BASE
  SCM_ASSERT (!SCM_IMP (a), a, SCM_ARG1, FUNC_NAME);
  switch (SCM_TYP7 (a))
    {
    default:
      SCM_WRONG_TYPE_ARG (1, a);
    case scm_tc7_vector:
    case scm_tc7_wvect:
      m = scm_c_make_matrix (SCM_VECTOR_LENGTH (a), 1);
      break;
    case scm_tc7_byvect:
    case scm_tc7_uvect:
    case scm_tc7_ivect:
    case scm_tc7_fvect:
    case scm_tc7_cvect:
    case scm_tc7_dvect:
    case scm_tc7_svect:
#ifdef HAVE_LONG_LONGS
    case scm_tc7_llvect:
#endif
      m = scm_c_make_matrix (SCM_UVECTOR_LENGTH (a), 1);
      break;
    case scm_tc7_smob:
      if (!SCM_ARRAYP (a))
	SCM_WRONG_TYPE_ARG (1, a);
      {
	int k = SCM_ARRAY_NDIM (a);
	scm_t_array_dim *s = SCM_ARRAY_DIMS (a);
	if (k == 1)
	  m = scm_c_make_matrix (s[0].ubnd - s[0].lbnd + 1, 1);
	else if (k == 2)
	  {
	    m = scm_c_make_matrix (s[0].ubnd - s[0].lbnd + 1,
				   s[1].ubnd - s[1].lbnd + 1);
	    scm_array_copy_x (a, SCM_MATRIX_ARRAY (m));
	    return m;
	  }
	else
	  SCM_MISC_ERROR ("array must be one- or two-dimensional", SCM_EOL);
      }
    }
  scm_array_copy_x (a, scm_array_2d_as_1d (SCM_MATRIX_ARRAY (m)));
#else
  if (scm_is_generalized_vector (a))
    {
      scm_t_matrix_handle handle;
      double *e;
      size_t len = scm_c_generalized_vector_length (a), i;
      m = scm_c_make_matrix (len, 1);
      e = scm_f64_array_matrix_elements (m, &handle);
      for (i = 0; i < len; i++)
	e[i] = scm_to_double (scm_c_generalized_vector_ref (a, i));
      scm_matrix_handle_release (&handle);
    }
  else
    {
      scm_t_array_handle handle;
      scm_array_get_handle (a, &handle);
      if (scm_array_handle_rank (&handle) != 2)
	SCM_MISC_ERROR ("array must be one- or two-dimensional", SCM_EOL);
      scm_t_array_dim *dim = scm_array_handle_dims (&handle);
      m = scm_c_make_matrix (dim[0].ubnd - dim[0].lbnd + 1,
			     dim[1].ubnd - dim[1].lbnd + 1);
      scm_array_copy_x (a, SCM_MATRIX_ARRAY (m));
      scm_array_handle_release (&handle);
    }
#endif
  return m;
}
#undef FUNC_NAME

SCM_DEFINE (scm_f64_a2_tensor_sum_scalar, "f64a2:+scalar", 2, 0, 0,
	    (SCM x, SCM c),
	    "")
#define FUNC_NAME s_scm_f64_a2_tensor_sum_scalar
{
  SCM z;
  SCM_VALIDATE_F64_A2_TENSOR (1, x);
  z = scm_similar_matrix (x);
  scm_array_sum_scalar (SCM_MATRIX_ARRAY (z), SCM_MATRIX_ARRAY (x), c);
  return z;
}
#undef FUNC_NAME

SCM_DEFINE (scm_f64_a2_tensor_difference_scalar, "f64a2:-scalar", 2, 0, 0,
	    (SCM x, SCM c),
	    "")
#define FUNC_NAME s_scm_f64_a2_tensor_difference_scalar
{
  SCM z;
  SCM_VALIDATE_F64_A2_TENSOR (1, x);
  z = scm_similar_matrix (x);
  scm_array_difference_scalar (SCM_MATRIX_ARRAY (z), SCM_MATRIX_ARRAY (x), c);
  return z;
}
#undef FUNC_NAME

SCM_DEFINE (scm_f64_a2_tensor_scalar_difference, "f64a2:scalar-", 2, 0, 0,
	    (SCM c, SCM x),
	    "")
#define FUNC_NAME s_scm_f64_a2_tensor_scalar_difference
{
  SCM z;
  SCM_VALIDATE_F64_A2_TENSOR (1, x);
  z = scm_similar_matrix (x);
  scm_array_scalar_difference (SCM_MATRIX_ARRAY (z), c, SCM_MATRIX_ARRAY (x));
  return z;
}
#undef FUNC_NAME

SCM_DEFINE (scm_f64_a2_tensor_product_scalar, "f64a2:*scalar", 2, 0, 0,
	    (SCM x, SCM c),
	    "")
#define FUNC_NAME s_scm_f64_a2_tensor_product_scalar
{
  SCM z;
  SCM_VALIDATE_F64_A2_TENSOR (1, x);
  z = scm_similar_matrix (x);
  scm_array_product_scalar (SCM_MATRIX_ARRAY (z), SCM_MATRIX_ARRAY (x), c);
  return z;
}
#undef FUNC_NAME

SCM_DEFINE (scm_f64_a2_tensor_quotient_scalar, "f64a2:/scalar", 2, 0, 0,
	    (SCM x, SCM c),
	    "")
#define FUNC_NAME s_scm_f64_a2_tensor_quotient_scalar
{
  SCM z;
  SCM_VALIDATE_F64_A2_TENSOR (1, x);
  z = scm_similar_matrix (x);
  scm_array_quotient_scalar (SCM_MATRIX_ARRAY (z), SCM_MATRIX_ARRAY (x), c);
  return z;
}
#undef FUNC_NAME

SCM_DEFINE (scm_f64_a2_tensor_scalar_quotient, "f64a2:scalar/", 2, 0, 0,
	    (SCM c, SCM x),
	    "")
#define FUNC_NAME s_scm_f64_a2_tensor_scalar_quotient
{
  SCM z;
  SCM_VALIDATE_F64_A2_TENSOR (1, x);
  z = scm_similar_matrix (x);
  scm_array_scalar_quotient (SCM_MATRIX_ARRAY (z), c, SCM_MATRIX_ARRAY (x));
  return z;
}
#undef FUNC_NAME

SCM_DEFINE (scm_f64_a2_tensor_min_scalar, "f64a2:min-scalar", 2, 0, 0,
	    (SCM x, SCM c),
	    "")
#define FUNC_NAME s_scm_f64_a2_tensor_min_scalar
{
  SCM z;
  SCM_VALIDATE_F64_A2_TENSOR (1, x);
  z = scm_similar_matrix (x);
  scm_array_min_scalar (SCM_MATRIX_ARRAY (z), SCM_MATRIX_ARRAY (x), c);
  return z;
}
#undef FUNC_NAME

SCM_DEFINE (scm_f64_a2_tensor_max_scalar, "f64a2:max-scalar", 2, 0, 0,
	    (SCM x, SCM c),
	    "")
#define FUNC_NAME s_scm_f64_a2_tensor_max_scalar
{
  SCM z;
  SCM_VALIDATE_F64_A2_TENSOR (1, x);
  z = scm_similar_matrix (x);
  scm_array_max_scalar (SCM_MATRIX_ARRAY (z), SCM_MATRIX_ARRAY (x), c);
  return z;
}
#undef FUNC_NAME

SCM_DEFINE (scm_f64_a2_tensor_elementwise_sum, "f64a2:.+", 2, 0, 0,
	    (SCM x, SCM y),
	    "")
#define FUNC_NAME s_scm_f64_a2_tensor_elementwise_sum
{
  SCM z;
  SCM_VALIDATE_F64_A2_TENSOR (1, x);
  SCM_VALIDATE_F64_A2_TENSOR (2, y);
  z = scm_similar_matrix (x);
  scm_array_elementwise_sum (SCM_MATRIX_ARRAY (z),
			     SCM_MATRIX_ARRAY (x),
			     SCM_MATRIX_ARRAY (y));
  return z;
}
#undef FUNC_NAME

SCM_DEFINE (scm_f64_a2_tensor_elementwise_difference, "f64a2:.-", 2, 0, 0,
	    (SCM x, SCM y),
	    "")
#define FUNC_NAME s_scm_f64_a2_tensor_elementwise_difference
{
  SCM z;
  SCM_VALIDATE_F64_A2_TENSOR (1, x);
  SCM_VALIDATE_F64_A2_TENSOR (2, y);
  z = scm_similar_matrix (x);
  scm_array_elementwise_difference (SCM_MATRIX_ARRAY (z),
				    SCM_MATRIX_ARRAY (x),
				    SCM_MATRIX_ARRAY (y));
  return z;
}
#undef FUNC_NAME

SCM_DEFINE (scm_f64_a2_tensor_elementwise_product, "f64a2:.*", 2, 0, 0,
	    (SCM x, SCM y),
	    "")
#define FUNC_NAME s_scm_f64_a2_tensor_elementwise_product
{
  SCM z;
  SCM_VALIDATE_F64_A2_TENSOR (1, x);
  SCM_VALIDATE_F64_A2_TENSOR (2, y);
  z = scm_similar_matrix (x);
  scm_array_elementwise_product (SCM_MATRIX_ARRAY (z),
				 SCM_MATRIX_ARRAY (x),
				 SCM_MATRIX_ARRAY (y));
  return z;
}
#undef FUNC_NAME

SCM_DEFINE (scm_f64_a2_tensor_elementwise_quotient, "f64a2:./", 2, 0, 0,
	    (SCM x, SCM y),
	    "")
#define FUNC_NAME s_scm_f64_a2_tensor_elementwise_quotient
{
  SCM z;
  SCM_VALIDATE_F64_A2_TENSOR (1, x);
  SCM_VALIDATE_F64_A2_TENSOR (2, y);
  z = scm_similar_matrix (x);
  scm_array_elementwise_quotient (SCM_MATRIX_ARRAY (z),
				  SCM_MATRIX_ARRAY (x),
				  SCM_MATRIX_ARRAY (y));
  return z;
}
#undef FUNC_NAME

SCM_DEFINE (scm_f64_a2_tensor_product, "f64a2:*", 2, 0, 0,
	    (SCM x, SCM y),
	    "")
#define FUNC_NAME s_scm_f64_a2_tensor_product
{
  SCM z;
  SCM_VALIDATE_F64_A2_TENSOR (1, x);
  SCM_VALIDATE_F64_A2_TENSOR (2, y);
  z = scm_c_make_matrix (SCM_MATRIX_DIM1 (x), SCM_MATRIX_DIM2 (y));
  scm_array_product (SCM_MATRIX_ARRAY (z),
		     SCM_MATRIX_ARRAY (x),
		     SCM_MATRIX_ARRAY (y));
  return z;
}
#undef FUNC_NAME

SCM_DEFINE (scm_f64_a2_tensor_min, "f64a2:min", 1, 0, 0,
	    (SCM x),
	    "")
#define FUNC_NAME s_scm_f64_a2_tensor_min
{
  SCM_VALIDATE_F64_A2_TENSOR (1, x);
  return scm_array_min (SCM_MATRIX_ARRAY (x));
}
#undef FUNC_NAME

SCM_DEFINE (scm_f64_a2_tensor_max, "f64a2:max", 1, 0, 0,
	    (SCM x),
	    "")
#define FUNC_NAME s_scm_f64_a2_tensor_max
{
  SCM_VALIDATE_F64_A2_TENSOR (1, x);
  return scm_array_max (SCM_MATRIX_ARRAY (x));
}
#undef FUNC_NAME

SCM_DEFINE (scm_matrix_up, "matrix:up", 0, 0, 1,
	    (SCM args),
	    "")
#define FUNC_NAME s_scm_matrix_up
{
  int i = 0;
  SCM ls = args;
  SCM m;
  scm_t_matrix_handle h;
  double *e;
  while (!SCM_NULLP (ls))
    {
      ++i;
      ls = SCM_CDR (ls);
    }
  m = scm_c_make_matrix (i, 1);
  e = scm_f64_array_matrix_elements (m, &h);
  i = 0;
  ls = args;
  while (!SCM_NULLP (ls))
    {
      e[i] = SCM_NUM2DOUBLE (i + 1, SCM_CAR (ls));
      i = i + 1;
      ls = SCM_CDR (ls);
    }
  scm_matrix_handle_release (&h);
  return m;
}
#undef FUNC_NAME

SCM_DEFINE (scm_matrix_down, "matrix:down", 0, 0, 1,
	    (SCM args),
	    "")
#define FUNC_NAME s_scm_matrix_down
{
  int i = 0;
  SCM ls = args;
  SCM m;
  scm_t_matrix_handle h;
  double *e;
  while (!SCM_NULLP (ls))
    {
      ++i;
      ls = SCM_CDR (ls);
    }
  m = scm_c_make_matrix (1, i);
  e = scm_f64_array_matrix_elements (m, &h);
  i = 0;
  ls = args;
  while (!SCM_NULLP (ls))
    {
      e[i] = SCM_NUM2DOUBLE (i + 1, SCM_CAR (ls));
      i = i + 1;
      ls = SCM_CDR (ls);
    }
  scm_matrix_handle_release (&h);
  return m;
}
#undef FUNC_NAME

void
scm_init_math_matrix (void *dummy)
{
  /* Need to initialize libguile-math-matrix-2d-array here in case the
     dynamic linker provides local scope. */
  scm_init_math_matrix_2d_array (dummy);
#include "matrix.x"
  make_var
    = scm_c_module_lookup (scm_resolve_module (scm_c_read_string ("(oop goops)")),
			   "make");
  scm_class_f64_array_matrix = SCM_BOOL_F;
  matrix_cache = scm_make_vector (SCM_MAKINUM (8), SCM_EOL);
  scm_gc_register_root (&matrix_cache);
  matrices = SCM_EOL;
  {
    int i, b, f;
    i = 0;
    for (b = 0, f = 1; b <= 8; ++b, f <<= 1)
      while (i < f)
	logtab[i++] = b;
  }
  scm_c_hook_add (&scm_before_sweep_c_hook, scan_matrices, 0, 0);
}
