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
 * If you do not wish that, delete this exception notice.
 */


#include <goops.h>

#include "2d-array.h"

#include "matrix.h"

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
#define SCM_SET_MATRIX_BIN(m, x) (SCM_STRUCT_DATA (m)[2] = (scm_bits_t) (x))

#define SCM_MATRIX_BASE(m) SCM_ARRAY_BASE (SCM_MATRIX_ARRAY (m))
#define SCM_MATRIX_DIM1(m) (SCM_ARRAY_DIMS (SCM_MATRIX_ARRAY (m))[0].ubnd + 1)
#define SCM_MATRIX_DIM2(m) (SCM_ARRAY_DIMS (SCM_MATRIX_ARRAY (m))[1].ubnd + 1)
#define SCM_SET_MATRIX_BASE(m, b) (SCM_ARRAY_BASE (SCM_MATRIX_ARRAY (m)) = (b))
#define SCM_SET_MATRIX_DIMS(m, r, c)				\
  do								\
    {								\
      scm_array_dim *d = SCM_ARRAY_DIMS (SCM_MATRIX_ARRAY (m));	\
      int cols = (c);						\
      d[0].lbnd = 0;						\
      d[0].ubnd = (r) - 1;					\
      d[0].inc = cols;						\
      d[1].lbnd = 0;						\
      d[1].ubnd = cols - 1;					\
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

#define SCM_SIMILAR_MATRIX(into, orig)			\
  SCM_NEW_MATRIX_FROM_BIN (into,			\
			   SCM_MATRIX_BIN (orig),	\
			   SCM_MATRIX_DIM1 (orig),	\
			   SCM_MATRIX_DIM2 (orig))

static SCM goops_lookup_closure;

static SCM scm_class_matrix;

static SCM matrix_cache;
static SCM matrices;

static int logtab[256];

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
      loc = &SCM_MATRIX_NEXT (next);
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
	SCM_SETGC8MARK (m);
	SCM_SET_MATRIX_NEXT (m, SCM_VELTS (matrix_cache)[bin]);
	SCM_VELTS (matrix_cache)[bin] = m;
      }
    }
  *loc = SCM_EOL;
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
SCM_SYMBOL (sym_make, "make");

SCM
scm_alloc_matrix (int bin)
{
  SCM a;
  int len;
  scm_bits_t *m;
  len = 1 << (bin + MIN_BINSIZE);
  m = scm_must_malloc (sizeof (scm_array) + 2 * sizeof (scm_array_dim),
		       "array");
  m[0] = scm_nullvect;
  SCM_NEWSMOB (a,
	       ((long) 2 << 17) + SCM_ARRAY_CONTIGUOUS + scm_tc16_array,
	       m);
  SCM_ARRAY_V (a) = scm_alloc_dvect (len);
  return scm_eval2 (SCM_LIST4 (sym_make, scm_class_matrix, k_array, a),
		    goops_lookup_closure);
}

SCM
scm_c_make_matrix (int rows, int cols)
{
  SCM m;
  int size = rows * cols;
  int n = size - 1;
  int nrest = n;
  int logsize = 0;
  int bin;
  nrest >>= 8;
  while (nrest)
    {
      logsize += 8;
      n = nrest;
      nrest >>= 8;
    }
  logsize += logtab[n & 0xff];
  bin = logsize <= MIN_BINSIZE ? 0 : logsize - MIN_BINSIZE;
  if (bin >= SCM_LENGTH (matrix_cache))
    {
      int i = SCM_LENGTH (matrix_cache);
      scm_vector_set_length_x (matrix_cache, SCM_MAKINUM (bin + 1));
      for (; i <= bin; ++i)
	SCM_VELTS (matrix_cache)[i] = SCM_EOL;
    }
  SCM_NEW_MATRIX_FROM_BIN (m, bin, rows, cols);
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

void
scm_init_matrix ()
{
  SCM array_module = scm_make_module (scm_read_0str ("(math matrix)"));
  SCM old_module = scm_set_current_module (array_module);
#include "matrix.x"
  goops_lookup_closure
    = scm_module_lookup_closure (
	scm_resolve_module (scm_read_0str ("(oop goops)"))
      );
  scm_class_matrix = SCM_BOOL_F;
  matrix_cache = scm_protect_object (scm_make_vector (SCM_MAKINUM (8),
						      SCM_EOL));
  matrices = SCM_EOL;
  {
    int i, b, f;
    i = 0;
    for (b = 0, f = 1; b <= 8; ++b, f <<= 1)
      while (i < f)
	logtab[i++] = b;
  }
  scm_c_hook_add (&scm_before_sweep_c_hook, scan_matrices, 0, 0);
	
  scm_set_current_module (old_module);
}

#if 0
void
scm_init_math_matrix_guilematrix_module ()
{
  scm_register_module_xxx ("math matrix guilematrix", (void *) scm_init_matrix);
}
#endif
