/*	Copyright (C) 2000, 2001, 2002, 2003 Free Software Foundation, Inc.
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

#include "matrix/2d-array.h"

#include "matrix.h"

#include "compat.h"

#define MIN_BINSIZE 4

#define SCM_VALIDATE_MATRIX(pos, m) \
  do { \
    SCM_ASSERT (SCM_STRUCTP (m) && SCM_CLASS_OF (m) == scm_class_matrix, \
		m, pos, FUNC_NAME); \
  } while (0)

#define SCM_MATRIX_ARRAY(m) SCM_PACK (SCM_STRUCT_DATA (m)[0])
#define SCM_MATRIX_NEXT(m) SCM_PACK (SCM_STRUCT_DATA (m)[1])
#define SCM_MATRIX_BIN(m) ((int) SCM_STRUCT_DATA (m)[2])
#define SCM_SET_MATRIX_ARRAY(m, x) (SCM_STRUCT_DATA (m)[0] = SCM_UNPACK (x))
#define SCM_SET_MATRIX_NEXT(m, x) (SCM_STRUCT_DATA (m)[1] = SCM_UNPACK (x))
#define SCM_SET_MATRIX_BIN(m, x) (SCM_STRUCT_DATA (m)[2] = (scm_t_bits) (x))

#define SCM_MATRIX_BASE(m) SCM_ARRAY_BASE (SCM_MATRIX_ARRAY (m))
#define SCM_MATRIX_DIM1(m) (SCM_ARRAY_DIMS (SCM_MATRIX_ARRAY (m))[0].ubnd + 1)
#define SCM_MATRIX_DIM2(m) (SCM_ARRAY_DIMS (SCM_MATRIX_ARRAY (m))[1].ubnd + 1)
#define SCM_SET_MATRIX_BASE(m, b) (SCM_ARRAY_BASE (SCM_MATRIX_ARRAY (m)) = (b))
#define SCM_SET_MATRIX_DIMS(m, r, c)				\
  do								\
    {								\
      scm_t_array_dim *d = SCM_ARRAY_DIMS (SCM_MATRIX_ARRAY (m));	\
      int _cols = (c);						\
      d[0].lbnd = 0;						\
      d[0].ubnd = (r) - 1;					\
      d[0].inc = _cols;						\
      d[1].lbnd = 0;						\
      d[1].ubnd = _cols - 1;					\
      d[1].inc = 1;						\
    }								\
  while (0)

#define SCM_NEW_MATRIX_FROM_BIN(into, bin, r, c)		\
  do								\
    {								\
      if (SCM_IMP (SCM_VELTS (matrix_cache)[bin]))		\
	{							\
	  into = scm_alloc_matrix (bin);			\
	}							\
      else							\
	{							\
	  into = SCM_VELTS (matrix_cache)[bin];			\
	  SCM_VELTS (matrix_cache)[bin] =			\
	    SCM_MATRIX_NEXT (SCM_VELTS (matrix_cache)[bin]);	\
	}							\
      SCM_SET_MATRIX_NEXT (into, matrices);			\
      matrices = into;						\
      SCM_SET_MATRIX_BASE (into, 0);				\
      SCM_SET_MATRIX_DIMS (into, r, c);				\
    }								\
  while (0)

#define SCM_SIMILAR_MATRIX(into, orig)				\
  do								\
    {								\
      int _bin = (SCM_MATRIX_BIN (orig) < 0			\
		  ? scm_compute_bin (SCM_MATRIX_DIM1 (orig),	\
				     SCM_MATRIX_DIM2 (orig))	\
		  : SCM_MATRIX_BIN (orig));			\
      SCM_NEW_MATRIX_FROM_BIN (into,				\
			       _bin,				\
			       SCM_MATRIX_DIM1 (orig),		\
			       SCM_MATRIX_DIM2 (orig));		\
    }								\
  while (0)

static SCM make_var;

static SCM scm_class_matrix;

static SCM matrix_cache;
static SCM matrices;

static int logtab[256];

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
  SCM *loc = &matrices;
  SCM next = *loc;
  /* skipping */
  while (SCM_NNULLP (next))
    {
      if (!SCM_GC8MARKP (SCM_MATRIX_ARRAY (next)))
	goto free;
    skip:
#if 0 /* PPEXPAND */
      loc = &SCM_MATRIX_NEXT (next);
#else /* PPEXPAND */


loc =
  &(/* (SCM) */
    (((scm_t_bits
       *) ((((const scm_t_bits
	      *) ((scm_t_cell *) (((scm_t_bits) ((next))))))[(1)])))[1]));
#endif /* PPEXPAND */
      next = *loc;
    }
  return 0;
  /* freeing */
  while (SCM_NNULLP (next))
    {
      if (SCM_GC8MARKP (SCM_MATRIX_ARRAY (next)))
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
	SCM_VELTS (matrix_cache)[bin] = m;
      }
    }
  *loc = SCM_EOL;
  mark_matrix_cache (matrix_cache);
  return 0;
}

SCM_DEFINE (scm_matrix_init, "matrix:init", 1, 0, 0,
	    (SCM m),
	    "")
#define FUNC_NAME s_scm_matrix_init
{
  scm_class_matrix = m;
  return SCM_UNSPECIFIED;
}
#undef FUNC_NAME

SCM_KEYWORD (k_array, "array");

SCM
scm_alloc_matrix (int bin)
{
  SCM res, a;
  int len;
  scm_t_bits *m;
  len = 1 << (bin + MIN_BINSIZE);
  m = scm_gc_malloc (sizeof (scm_t_array) + 2 * sizeof (scm_t_array_dim),
		     "array");
  m[0] = (scm_t_bits) scm_nullvect;
  SCM_NEWSMOB (a,
	       ((long) 2 << 17) + SCM_ARRAY_FLAG_CONTIGUOUS + scm_tc16_array,
	       m);
  SCM_ARRAY_V (a) = scm_alloc_dvect (len);
  res = scm_call_3 (SCM_VARIABLE_REF (make_var), scm_class_matrix, k_array, a);
  SCM_SET_MATRIX_BIN (res, bin);
  return res;
}

int
scm_compute_bin (int rows, int cols)
{
  int size = rows * cols;
  int n = size - 1;
  int nrest = n;
  int logsize = 0;
  nrest >>= 8;
  while (nrest)
    {
      logsize += 8;
      n = nrest;
      nrest >>= 8;
    }
  logsize += logtab[n & 0xff];
  return logsize <= MIN_BINSIZE ? 0 : logsize - MIN_BINSIZE;
}

SCM
scm_c_make_matrix (int rows, int cols)
{
  SCM m;
  int bin = scm_compute_bin (rows, cols);
  if (bin >= SCM_VECTOR_LENGTH (matrix_cache))
    {
      int i, old_length = SCM_VECTOR_LENGTH (matrix_cache);
      SCM new_cache = scm_c_make_vector (bin + 1, SCM_EOL);
      for (i = 0; i < old_length; ++i)
	SCM_VELTS (new_cache)[i] = SCM_VELTS (matrix_cache)[i];
      matrix_cache = new_cache;
    }
#if 0 /* PPEXPAND */
  SCM_NEW_MATRIX_FROM_BIN (m, bin, rows, cols);
#else /* PPEXPAND */


do
  {
    if ((6 &
	 ((scm_t_bits)
	  (((const SCM
	     *) ((((const scm_t_bits
		    *) ((scm_t_cell
			 *) (((scm_t_bits) ((matrix_cache))))))[(1)])))
	   [bin]))))
      {
	m = scm_alloc_matrix (bin);
      }
    else
      {
	m =
	  ((const SCM
	    *) ((((const scm_t_bits
		   *) ((scm_t_cell
			*) (((scm_t_bits) ((matrix_cache))))))[(1)])))[bin];
	((const SCM
	  *) ((((const scm_t_bits
		 *) ((scm_t_cell
		      *) (((scm_t_bits) ((matrix_cache))))))[(1)])))[bin] =
	  ((SCM)
	   (((scm_t_bits
	      *) ((((const scm_t_bits
		     *) ((scm_t_cell
			  *) (((scm_t_bits)
			       ((((const SCM
				   *) ((((const scm_t_bits
					  *) ((scm_t_cell
					       *) (((scm_t_bits)
						    ((matrix_cache))))))[(1)])))[bin]))))))[(1)])))[1]));
      }
    (((scm_t_bits
       *) ((((const scm_t_bits
	      *) ((scm_t_cell *) (((scm_t_bits) ((m))))))[(1)])))[1] =
     ((scm_t_bits) (matrices)));
    matrices = m;
    ((((scm_t_array
	*) ((((const scm_t_bits
	       *) ((scm_t_cell
		    *) (((scm_t_bits)
			 ((((SCM)
			    (((scm_t_bits
			       *) ((((const scm_t_bits
				      *) ((scm_t_cell
					   *) (((scm_t_bits) ((m))))))[(1)])))
			     [0]))))))))[(1)])))->base) = (0));
    do
      {
	scm_t_array_dim *d =
	  ((scm_t_array_dim
	    *) ((char
		 *) ((scm_t_array
		      *) ((((const scm_t_bits
			     *) ((scm_t_cell
				  *) (((scm_t_bits)
				       ((((SCM)
					  (((scm_t_bits
					     *) ((((const scm_t_bits
						    *) ((scm_t_cell
							 *) (((scm_t_bits)
							      ((m))))))[(1)])))[0]))))))))[(1)]))) + sizeof (scm_t_array)));
	int _cols = (cols);
	d[0].lbnd = 0;
	d[0].ubnd = (rows) - 1;
	d[0].inc = _cols;
	d[1].lbnd = 0;
	d[1].ubnd = _cols - 1;
	d[1].inc = 1;
      }
    while (0);
  }
while (0);
#endif /* PPEXPAND */
  return m;
}

SCM_DEFINE (scm_make_matrix, "make-matrix", 2, 0, 0,
	    (SCM rows, SCM cols),
	    "")
#define FUNC_NAME s_scm_make_matrix
{
  SCM_VALIDATE_INUM (1, rows);
  SCM_VALIDATE_INUM (2, cols);
  return scm_c_make_matrix (SCM_INUM (rows), SCM_INUM (cols));
}
#undef FUNC_NAME

SCM_DEFINE (scm_matrix_sum_scalar, "matrix:+scalar", 2, 0, 0,
	    (SCM x, SCM c),
	    "")
#define FUNC_NAME s_scm_matrix_sum_scalar
{
  SCM z;
  SCM_VALIDATE_MATRIX (1, x);
  SCM_SIMILAR_MATRIX (z, x);
  scm_array_sum_scalar (SCM_MATRIX_ARRAY (z), SCM_MATRIX_ARRAY (x), c);
  return z;
}
#undef FUNC_NAME

SCM_DEFINE (scm_matrix_difference_scalar, "matrix:-scalar", 2, 0, 0,
	    (SCM x, SCM c),
	    "")
#define FUNC_NAME s_scm_matrix_difference_scalar
{
  SCM z;
  SCM_VALIDATE_MATRIX (1, x);
  SCM_SIMILAR_MATRIX (z, x);
  scm_array_difference_scalar (SCM_MATRIX_ARRAY (z), SCM_MATRIX_ARRAY (x), c);
  return z;
}
#undef FUNC_NAME

SCM_DEFINE (scm_matrix_scalar_difference, "matrix:scalar-", 2, 0, 0,
	    (SCM c, SCM x),
	    "")
#define FUNC_NAME s_scm_matrix_scalar_difference
{
  SCM z;
  SCM_VALIDATE_MATRIX (1, x);
  SCM_SIMILAR_MATRIX (z, x);
  scm_array_difference_scalar (SCM_MATRIX_ARRAY (z), c, SCM_MATRIX_ARRAY (x));
  return z;
}
#undef FUNC_NAME

SCM_DEFINE (scm_matrix_product_scalar, "matrix:*scalar", 2, 0, 0,
	    (SCM x, SCM c),
	    "")
#define FUNC_NAME s_scm_matrix_product_scalar
{
  SCM z;
  SCM_VALIDATE_MATRIX (1, x);
  SCM_SIMILAR_MATRIX (z, x);
  scm_array_product_scalar (SCM_MATRIX_ARRAY (z), SCM_MATRIX_ARRAY (x), c);
  return z;
}
#undef FUNC_NAME

SCM_DEFINE (scm_matrix_quotient_scalar, "matrix:/scalar", 2, 0, 0,
	    (SCM x, SCM c),
	    "")
#define FUNC_NAME s_scm_matrix_quotient_scalar
{
  SCM z;
  SCM_VALIDATE_MATRIX (1, x);
  SCM_SIMILAR_MATRIX (z, x);
  scm_array_quotient_scalar (SCM_MATRIX_ARRAY (z), SCM_MATRIX_ARRAY (x), c);
  return z;
}
#undef FUNC_NAME

SCM_DEFINE (scm_matrix_scalar_quotient, "matrix:scalar/", 2, 0, 0,
	    (SCM c, SCM x),
	    "")
#define FUNC_NAME s_scm_matrix_scalar_quotient
{
  SCM z;
  SCM_VALIDATE_MATRIX (1, x);
  SCM_SIMILAR_MATRIX (z, x);
  scm_array_quotient_scalar (SCM_MATRIX_ARRAY (z), c, SCM_MATRIX_ARRAY (x));
  return z;
}
#undef FUNC_NAME

SCM_DEFINE (scm_matrix_min_scalar, "matrix:min-scalar", 2, 0, 0,
	    (SCM x, SCM c),
	    "")
#define FUNC_NAME s_scm_matrix_min_scalar
{
  SCM z;
  SCM_VALIDATE_MATRIX (1, x);
  SCM_SIMILAR_MATRIX (z, x);
  scm_array_min_scalar (SCM_MATRIX_ARRAY (z), SCM_MATRIX_ARRAY (x), c);
  return z;
}
#undef FUNC_NAME

SCM_DEFINE (scm_matrix_max_scalar, "matrix:max-scalar", 2, 0, 0,
	    (SCM x, SCM c),
	    "")
#define FUNC_NAME s_scm_matrix_max_scalar
{
  SCM z;
  SCM_VALIDATE_MATRIX (1, x);
  SCM_SIMILAR_MATRIX (z, x);
  scm_array_max_scalar (SCM_MATRIX_ARRAY (z), SCM_MATRIX_ARRAY (x), c);
  return z;
}
#undef FUNC_NAME

SCM_DEFINE (scm_matrix_elementwise_sum, "matrix:.+", 2, 0, 0,
	    (SCM x, SCM y),
	    "")
#define FUNC_NAME s_scm_matrix_elementwise_sum
{
  SCM z;
  SCM_VALIDATE_MATRIX (1, x);
  SCM_VALIDATE_MATRIX (2, y);
  SCM_SIMILAR_MATRIX (z, x);
  scm_array_elementwise_sum (SCM_MATRIX_ARRAY (z),
			     SCM_MATRIX_ARRAY (x),
			     SCM_MATRIX_ARRAY (y));
  return z;
}
#undef FUNC_NAME

SCM_DEFINE (scm_matrix_elementwise_difference, "matrix:.-", 2, 0, 0,
	    (SCM x, SCM y),
	    "")
#define FUNC_NAME s_scm_matrix_elementwise_difference
{
  SCM z;
  SCM_VALIDATE_MATRIX (1, x);
  SCM_VALIDATE_MATRIX (2, y);
  SCM_SIMILAR_MATRIX (z, x);
  scm_array_elementwise_difference (SCM_MATRIX_ARRAY (z),
				    SCM_MATRIX_ARRAY (x),
				    SCM_MATRIX_ARRAY (y));
  return z;
}
#undef FUNC_NAME

SCM_DEFINE (scm_matrix_elementwise_product, "matrix:.*", 2, 0, 0,
	    (SCM x, SCM y),
	    "")
#define FUNC_NAME s_scm_matrix_elementwise_product
{
  SCM z;
  SCM_VALIDATE_MATRIX (1, x);
  SCM_VALIDATE_MATRIX (2, y);
  SCM_SIMILAR_MATRIX (z, x);
  scm_array_elementwise_product (SCM_MATRIX_ARRAY (z),
				 SCM_MATRIX_ARRAY (x),
				 SCM_MATRIX_ARRAY (y));
  return z;
}
#undef FUNC_NAME

SCM_DEFINE (scm_matrix_elementwise_quotient, "matrix:./", 2, 0, 0,
	    (SCM x, SCM y),
	    "")
#define FUNC_NAME s_scm_matrix_elementwise_quotient
{
  SCM z;
  SCM_VALIDATE_MATRIX (1, x);
  SCM_VALIDATE_MATRIX (2, y);
  SCM_SIMILAR_MATRIX (z, x);
  scm_array_elementwise_quotient (SCM_MATRIX_ARRAY (z),
				  SCM_MATRIX_ARRAY (x),
				  SCM_MATRIX_ARRAY (y));
  return z;
}
#undef FUNC_NAME

SCM_DEFINE (scm_matrix_product, "matrix:*", 2, 0, 0,
	    (SCM x, SCM y),
	    "")
#define FUNC_NAME s_scm_matrix_product
{
  SCM z;
  SCM_VALIDATE_MATRIX (1, x);
  SCM_VALIDATE_MATRIX (2, y);
  SCM_SIMILAR_MATRIX (z, x);
  scm_array_product (SCM_MATRIX_ARRAY (z),
		     SCM_MATRIX_ARRAY (x),
		     SCM_MATRIX_ARRAY (y));
  return z;
}
#undef FUNC_NAME

void
scm_init_math_matrix (void *dummy)
{
#include "matrix.x"
  make_var
    = scm_c_module_lookup (scm_resolve_module (scm_c_read_string ("(oop goops)")),
			   "make");
  scm_class_matrix = SCM_BOOL_F;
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
