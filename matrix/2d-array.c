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


#include "2d-array.h"

#include <string.h>
#include <math.h>

#include "../config.h"
#include "../compat.h"

#ifdef SCM_UVECTOR_BASE
SCM
scm_alloc_dvect (int len)
{
#ifndef SCM_UVECTOR_BASE
  return scm_make_f64vector (SCM_MAKINUM (len), SCM_UNDEFINED);
#else
#ifdef HAVE_SCM_CELL
  return scm_cell (SCM_MAKE_UVECTOR_TAG (len, scm_tc7_dvect),
		   (scm_t_bits) scm_gc_malloc (sizeof (double) * len,
					       "2d-array"));
#else
  SCM v;
  SCM_NEWCELL (v);
  SCM_SET_UVECTOR_BASE (v,
			scm_gc_malloc (len ? sizeof (double) * len : 1,
				       "2d-array"));
  SCM_SET_UVECTOR_LENGTH (v, len, scm_tc7_dvect);
  return v;
#endif
#endif
}
#endif

#ifndef SCM_UVECTOR_BASE
SCM_GLOBAL_SYMBOL (scm_sym_f64, "f64");
#endif

SCM_DEFINE (scm_array_2d_make, "array:2d-make", 2, 0, 0,
	    (SCM rows, SCM cols),
	    "")
#define FUNC_NAME s_scm_array_2d_make
{
#ifndef SCM_UVECTOR_BASE
  return scm_make_typed_array (scm_sym_f64, SCM_UNSPECIFIED,
			       scm_list_2 (rows, cols));
#else
  SCM a;
  int r, c, len;
  scm_t_bits *m;
  scm_t_array_dim *d;
  SCM_VALIDATE_INUM_MIN_COPY (1, rows, 0, r);
  SCM_VALIDATE_INUM_MIN_COPY (2, cols, 0, c);
  len = r * c;
  SCM_ASSERT_RANGE (0, scm_list_2 (rows, cols), len <= SCM_UVECTOR_MAX_LENGTH);
  m = scm_gc_malloc (sizeof (scm_t_array) + 2 * sizeof (scm_t_array_dim),
		     "array");
  m[0] = (scm_t_bits) scm_nullvect;
  SCM_NEWSMOB (a,
	       ((long) 2 << 17) + SCM_ARRAY_FLAG_CONTIGUOUS + scm_tc16_array,
	       m);
  SCM_ARRAY_BASE (a) = 0;
  d = SCM_ARRAY_DIMS (a);
  d[0].lbnd = 0;
  d[0].inc = c ? c : 1;
  d[1].lbnd = 0;
  d[1].inc = 1;
  SCM_ARRAY_V (a) = scm_alloc_dvect (len);
  SCM_ARRAY_DIMS (a)[0].ubnd = r - 1;
  SCM_ARRAY_DIMS (a)[1].ubnd = c - 1;
  return a;
#endif
}
#undef FUNC_NAME

SCM_DEFINE (scm_array_dim1, "array:dim1", 1, 0, 0,
	    (SCM array),
	    "")
#define FUNC_NAME s_scm_array_dim1
{
  scm_t_array_handle handle;
  scm_t_array_dim *dim;
  SCM dim1;
  SCM_VALIDATE_2D_DARRAY_GET (1, array, &handle);
  dim = scm_array_handle_dims (&handle);
  dim1 = SCM_MAKINUM (dim[0].ubnd - dim[0].lbnd + 1);
  scm_array_handle_release (&handle);
  return dim1;
}
#undef FUNC_NAME

SCM_DEFINE (scm_array_dim2, "array:dim2", 1, 0, 0,
	    (SCM array),
	    "")
#define FUNC_NAME s_scm_array_dim2
{
  scm_t_array_handle handle;
  scm_t_array_dim *dim;
  SCM dim2;
  SCM_VALIDATE_2D_DARRAY_GET (1, array, &handle);
  dim = scm_array_handle_dims (&handle);
  dim2 = SCM_MAKINUM (dim[1].ubnd - dim[1].lbnd + 1);
  scm_array_handle_release (&handle);
  return dim2;
}
#undef FUNC_NAME

SCM_DEFINE (scm_array_inc1, "array:inc1", 1, 0, 0,
	    (SCM array),
	    "")
#define FUNC_NAME s_scm_array_inc1
{
  scm_t_array_handle handle;
  scm_t_array_dim *dim;
  SCM inc;
  SCM_VALIDATE_2D_DARRAY_GET (1, array, &handle);
  dim = scm_array_handle_dims (&handle);
  inc = SCM_MAKINUM (dim[0].inc);
  scm_array_handle_release (&handle);
  return inc;
}
#undef FUNC_NAME

SCM_DEFINE (scm_array_inc2, "array:inc2", 1, 0, 0,
	    (SCM array),
	    "")
#define FUNC_NAME s_scm_array_inc2
{
  scm_t_array_handle handle;
  scm_t_array_dim *dim;
  SCM inc;
  SCM_VALIDATE_2D_DARRAY_GET (1, array, &handle);
  dim = scm_array_handle_dims (&handle);
  inc = SCM_MAKINUM (dim[1].inc);
  scm_array_handle_release (&handle);
  return inc;
}
#undef FUNC_NAME

SCM_DEFINE (scm_array_fop1, "array:fop1", 2, 0, 0,
	    (SCM op, SCM array),
	    "")
#define FUNC_NAME s_scm_array_fop1
{
  scm_t_array_handle handle;
  scm_t_array_dim *dim;
  int rows, cols;
  SCM res;
  SCM_VALIDATE_2D_DARRAY_GET (2, array, &handle);
  dim = scm_array_handle_dims (&handle);
  rows = dim[0].ubnd - dim[0].lbnd + 1;
  cols = dim[1].ubnd - dim[1].lbnd + 1;
  scm_array_handle_release (&handle);
  res = scm_array_2d_make (SCM_MAKINUM (rows), SCM_MAKINUM (cols));
  if (SCM_NIMP (op) && SCM_TYP7 (op) == scm_tc7_subr_2)
    SCM_SUBRF (op) (res, array);
  else
    scm_apply (op, scm_list_2 (res, array), SCM_EOL);
  return res;
}
#undef FUNC_NAME

SCM_DEFINE (scm_array_fop2, "array:fop2", 4, 0, 0,
	    (SCM op, SCM array1, SCM array2, SCM name),
	    "")
#define FUNC_NAME s_scm_array_fop2
{
  scm_t_array_handle handle1;
  scm_t_array_handle handle2;
  scm_t_array_dim *dim1;
  scm_t_array_dim *dim2;
  int rows1, cols1, rows2, cols2;
  SCM res;
  SCM_VALIDATE_2D_DARRAY_GET (2, array1, &handle1);
  SCM_VALIDATE_2D_DARRAY_GET (3, array2, &handle2);
  dim1 = scm_array_handle_dims (&handle1);
  rows1 = dim1[0].ubnd - dim1[0].lbnd + 1;
  cols1 = dim1[1].ubnd - dim1[1].lbnd + 1;
  dim2 = scm_array_handle_dims (&handle2);
  rows2 = dim2[0].ubnd - dim2[0].lbnd + 1;
  cols2 = dim2[1].ubnd - dim2[1].lbnd + 1;
  scm_array_handle_release (&handle1);
  scm_array_handle_release (&handle2);
  if (rows1 != rows2 || cols1 != cols2)
    {
      SCM_VALIDATE_SYMBOL (4, name);
      scm_misc_error (SCM_SYMBOL_CHARS (name),
		      "Matrix dimensions don't agree: (~A, ~A) != (~A, ~A)",
		      scm_list_4 (SCM_MAKINUM (rows1), SCM_MAKINUM (cols1),
				 SCM_MAKINUM (rows2), SCM_MAKINUM (cols2)));
    }
  res = scm_array_2d_make (SCM_MAKINUM (rows1), SCM_MAKINUM (cols1));
  if (SCM_NIMP (op) && SCM_TYP7 (op) == scm_tc7_subr_3)
    SCM_SUBRF (op) (res, array1, array2);
  else
    scm_apply (op, scm_list_3 (res, array1, array2), SCM_EOL);
  return res;
}
#undef FUNC_NAME

SCM_DEFINE (scm_array_2d_as_1d, "array:2d-as-1d", 1, 0, 0,
	    (SCM a),
	    "")
#define FUNC_NAME s_scm_array_2d_as_1d
{
  SCM res;
  int r, c, len;
  scm_t_array_dim *d;
  scm_t_array_handle handle, rhandle;
  SCM_VALIDATE_2D_DARRAY_GET (1, a, &handle);
  d = scm_array_handle_dims (&handle);
  r = d[0].ubnd - d[0].lbnd + 1;
  c = d[1].ubnd - d[1].lbnd + 1;
  len = r * c;
  res = scm_i_make_ra (1, 0);
  scm_array_get_handle (res, &rhandle);
  SCM_I_ARRAY_BASE (res) = SCM_I_ARRAY_BASE (a);
  d = scm_array_handle_dims (&rhandle);
  d[0].lbnd = 0;
  d[0].inc = 1;
  d[0].ubnd = len - 1;
  SCM_I_ARRAY_V (res) = SCM_I_ARRAY_V (a);
  scm_array_handle_release (&handle);
  scm_array_handle_release (&rhandle);
  return res;
}
#undef FUNC_NAME


#define HANDLE(NAME) NAME ## handle
#define DIM(NAME) NAME ## dim
#define MIN_I(NAME) DIM(NAME)[0].lbnd
#define MAX_I(NAME) DIM(NAME)[0].ubnd
#define INC_I(NAME) DIM(NAME)[0].inc
#define MIN_J(NAME) DIM(NAME)[1].lbnd
#define MAX_J(NAME) DIM(NAME)[1].ubnd
#define INC_J(NAME) DIM(NAME)[1].inc

#define DATA(NAME) NAME ## data
#define EV(NAME) NAME ## e
#define I(NAME) NAME ## i
#define J(NAME) NAME ## j
#define EI(NAME) NAME ## e[NAME ## i]
#define EJ(NAME) NAME ## e[NAME ## j]
#define E(NAME) EJ(NAME)

#define ARRAY_VARS(NAME) \
  scm_t_array_handle HANDLE (NAME); \
  scm_t_array_dim *DIM (NAME); \
  double *DATA (NAME)

#define PRE_PREP(NAME) \
  SCM_VALIDATE_2D_DARRAY_GET (1, NAME, &HANDLE (NAME)); \
  DIM (NAME) = scm_array_handle_dims (&HANDLE (NAME)) \

#define POST_PREP(NAME) \
  DATA (NAME) = scm_array_handle_f64_writable_elements (&HANDLE (NAME))

#define PREP_ARRAY(MAP, POS, NAME)		\
  PRE_PREP (NAME);				\
  MAP ## _PREP ## POS (POS, NAME);		\
  POST_PREP (NAME)

#define POST_BODY(NAME) \
  scm_array_handle_release (&HANDLE (NAME))

/*
 * Elementwise mapping over vectors
 */

#define MAPI_VARS int isize1

#define MAPI_PREP1(POS, NAME)					\
  isize1 = MAX_I (NAME) - MIN_I (NAME);				\
  SCM_ASSERT_RANGE (1, NAME, MAX_J (NAME) - MIN_J (NAME) == 0)

#define MAPI_PREP2(POS, NAME)					\
  SCM_ASSERT_RANGE (POS, NAME,					\
		    MAX_I (NAME) - MIN_I (NAME) == isize1	\
		    && MAX_J (NAME) - MIN_J (NAME) == 0)

#define MAPI2(Z, X, C)					\
  {							\
    register int J (Z), J (X);				\
    int max_zi = isize1 * INC_I (Z);			\
    {							\
      double *EV (Z) = DATA (Z);			\
      double *EV (X) = DATA (X);			\
      for (J (Z) = 0, J (X) = 0;			\
	   J (Z) <= max_zi;				\
	   J (Z) += INC_I (Z), J (X) += INC_I (X))	\
	C;						\
    }							\
  }

/*
 * Elementwise mapping over 2D matrices
 */

#define MAP_VARS int isize1, jsize1

#define MAP_PREP1(POS, NAME)		\
  isize1 = MAX_I (NAME) - MIN_I (NAME);	\
  jsize1 = MAX_J (NAME) - MIN_J (NAME)

#define MAP_PREP2(POS, NAME)					\
  SCM_ASSERT_RANGE (POS, NAME,					\
		    MAX_I (NAME) - MIN_I (NAME) == isize1	\
		    && MAX_J (NAME) - MIN_J (NAME) == jsize1)

#define MAP_PREP3 MAP_PREP2

#define MAP2(Z, X, C)					\
  {							\
    int zi, xi;						\
    register int J (Z), J (X);			\
    int max_zi = isize1 * INC_I (Z);			\
    int max_zj = jsize1 * INC_J (Z);			\
    for (zi = 0, xi = 0;				\
	 zi <= max_zi;					\
	 zi += INC_I (Z), xi += INC_I (X))		\
      {							\
	double *EV (Z) = &DATA (Z)[zi];			\
	double *EV (X) = &DATA (X)[xi];			\
	for (J (Z) = 0, J (X) = 0;			\
	     J (Z) <= max_zj;				\
	     J (Z) += INC_J (Z), J (X) += INC_J (X))	\
	  C;						\
      }							\
  }

#define MAP3(Z, X, Y, C)						    \
  {									    \
    int zi, xi, yi;							    \
    register int J (Z), J (X), J (Y);				    \
    int max_zi = isize1 * INC_I (Z);					    \
    int max_zj = jsize1 * INC_J (Z);					    \
    for (zi = 0, xi = 0, yi = 0;					    \
	 zi <= max_zi;							    \
	 zi += INC_I (Z), xi += INC_I (X), yi += INC_I (Y))		    \
      {									    \
	double *EV (Z) = &DATA (Z)[zi];					    \
	double *EV (X) = &DATA (X)[xi];					    \
	double *EV (Y) = &DATA (Y)[yi];					    \
	for (J (Z) = 0, J (X) = 0, J (Y) = 0;			    \
	     J (Z) <= max_zj;						    \
	     J (Z) += INC_J (Z), J (X) += INC_J (X), J (Y) += INC_J (Y)) \
	  C;								    \
      }									    \
  }

/*
 * Elementwise mapping over 2D matrix and outer product
 */

#define MAPO_VARS int isize1, jsize1

#define MAPO_PREP1(POS, NAME)		\
  isize1 = MAX_I (NAME) - MIN_I (NAME);	\
  jsize1 = MAX_J (NAME) - MIN_J (NAME)

#define MAPO_PREP2(POS, NAME)					\
  SCM_ASSERT_RANGE (POS, NAME,					\
		    MAX_I (NAME) - MIN_I (NAME) == isize1	\
		    && MAX_J (NAME) - MIN_J (NAME) == 0)

#define MAPO_PREP3(POS, NAME)					\
  SCM_ASSERT_RANGE (POS, NAME,					\
		    MAX_I (NAME) - MIN_I (NAME) == jsize1	\
		    && MAX_J (NAME) - MIN_J (NAME) == 0)

#define MAPO3(Z, X, Y, C)						    \
  {									    \
    int zi, xi;								    \
    register int J (Z), J (Y);						    \
    int max_zi = isize1 * INC_I (Z);					    \
    int max_zj = jsize1 * INC_J (Z);					    \
    double *EV (X) = DATA (X);					    \
    double *EV (Y) = DATA (Y);					    \
    for (zi = 0, xi = 0;						    \
	 zi <= max_zi;							    \
	 zi += INC_I (Z), xi += INC_J (X))				    \
      {									    \
	double *EV (Z) = &DATA (Z)[zi];					    \
	for (J (Z) = 0, J (Y) = 0;					    \
	     J (Z) <= max_zj;						    \
	     J (Z) += INC_J (Z), J (Y) += INC_J (Y))    		    \
	  C;								    \
      }									    \
  }

/*
 * Elementwise traversal of 2D matrices
 */

#define FOR_VARS MAP_VARS

#define FOR_PREP1 MAP_PREP1

#define FOR1(X, C)					\
  {							\
    int xi;						\
    register int J (X);					\
    int max_xi = isize1 * INC_I (X);			\
    int max_xj = jsize1 * INC_J (X);			\
    for (xi = 0, xi = 0;				\
	 xi <= max_xi;					\
	 xi += INC_I (X))				\
      {							\
	double *EV (X) = &DATA (X)[xi];			\
	for (J (X) = 0;					\
	     J (X) <= max_xj;				\
	     J (X) += INC_J (X))			\
	  C;						\
      }							\
  }

/*
 * Bodies of mapping procedures
 */

#define PROC1(MAP, X, C)			\
  {						\
    MAP ## _VARS;				\
    ARRAY_VARS (X);				\
    PREP_ARRAY (MAP, 1, X);			\
    MAP ## 1 (X, C);				\
    POST_BODY (X);				\
  }

#define PROC2(MAP, Z, X, C)			\
  {						\
    MAP ## _VARS;				\
    ARRAY_VARS (Z);				\
    ARRAY_VARS (X);				\
    PREP_ARRAY (MAP, 1, Z);			\
    PREP_ARRAY (MAP, 2, X);			\
    MAP ## 2 (Z, X, C);				\
    POST_BODY (X);				\
    POST_BODY (Z);				\
  }

#define PROC13(MAP, Z, X, C)			\
  {						\
    MAP ## _VARS;				\
    ARRAY_VARS (Z);				\
    ARRAY_VARS (X);				\
    PREP_ARRAY (MAP, 1, Z);			\
    PREP_ARRAY (MAP, 3, X);			\
    MAP ## 2 (Z, X, C);				\
    POST_BODY (X);				\
    POST_BODY (Z);				\
  }

#define PROC3(MAP, Z, X, Y, C)			\
  {						\
    MAP ## _VARS;				\
    ARRAY_VARS (Z);				\
    ARRAY_VARS (X);				\
    ARRAY_VARS (Y);				\
    PREP_ARRAY (MAP, 1, Z);			\
    PREP_ARRAY (MAP, 2, X);			\
    PREP_ARRAY (MAP, 3, Y);			\
    MAP ## 3 (Z, X, Y, C);			\
    POST_BODY (Y);				\
    POST_BODY (X);				\
    POST_BODY (Z);				\
  }

/*
 * C level support functions
 */

void
scm_c_array_for_each_index (void (*fn) (void *, int, int),
			    void *data,
			    SCM x)
{
  scm_t_array_handle handle;
  scm_t_array_dim *DIM (x);
  scm_array_get_handle (x, &handle);
  DIM (x) = scm_array_handle_dims (&handle);
  {
    int J (x);
    register int I (x);
    for (J (x) = MIN_J (x);
	 J (x) <= MAX_J (x);
	 ++J (x))
      {
	for (I (x) = MIN_I (x);
	     I (x) <= MAX_I (x);
	     ++I (x))
	  fn (data, I (x), J (x));
      }
  }
  scm_array_handle_release (&handle);
}

/*
 * Procedure instances
 */

typedef struct {
  scm_t_trampoline_2 call;
  SCM proc;
} trampoline_data;

static void
take_index (void *data, int i, int j)
{
  trampoline_data *t = (trampoline_data *) data;
  t->call (t->proc, SCM_MAKINUM (i), SCM_MAKINUM (j));
}

SCM_DEFINE (scm_array_for_each_index, "array:for-each-index", 2, 0, 0,
	    (SCM proc, SCM x),
	    "")
#define FUNC_NAME s_scm_array_for_each_index
{
  scm_t_array_handle handle;
  trampoline_data t;
  t.call = scm_trampoline_2 (proc);
  t.proc = proc;
  SCM_ASSERT_TYPE (t.call, proc, 1, FUNC_NAME, "procedure of arity 2");
  SCM_VALIDATE_2D_DARRAY_GET (2, x, &handle);
  scm_array_handle_release (&handle);
  scm_c_array_for_each_index (take_index, &t, x);
  return SCM_UNSPECIFIED;
}
#undef FUNC_NAME


SCM_DEFINE (scm_array_sum_scalar, "array:+scalar", 3, 0, 0,
	    (SCM z, SCM x, SCM c),
	    "")
#define FUNC_NAME s_scm_array_sum_scalar
{
  double val;
  SCM_VALIDATE_DOUBLE_COPY (3, c, val);
  PROC2 (MAP, z, x, E (z) = E (x) + val);
  return scm_return_first (z, x);
}
#undef FUNC_NAME

SCM_DEFINE (scm_array_difference_scalar, "array:-scalar", 3, 0, 0,
	    (SCM z, SCM x, SCM c),
	    "")
#define FUNC_NAME s_scm_array_difference_scalar
{
  double val;
  SCM_VALIDATE_DOUBLE_COPY (3, c, val);
  PROC2 (MAP, z, x, E (z) = E (x) - val);
  return scm_return_first (z, x);
}
#undef FUNC_NAME

SCM_DEFINE (scm_array_scalar_difference, "array:scalar-", 3, 0, 0,
	    (SCM z, SCM c, SCM x),
	    "")
#define FUNC_NAME s_scm_array_scalar_difference
{
  double val;
  SCM_VALIDATE_DOUBLE_COPY (2, c, val);
  PROC13 (MAP, z, x, E (z) = val - E (x));
  return scm_return_first (z, x);
}
#undef FUNC_NAME

SCM_DEFINE (scm_array_product_scalar, "array:*scalar", 3, 0, 0,
	    (SCM z, SCM x, SCM c),
	    "")
#define FUNC_NAME s_scm_array_product_scalar
{
  double val;
  SCM_VALIDATE_DOUBLE_COPY (3, c, val);
  PROC2 (MAP, z, x, E (z) = E (x) * val);
  return scm_return_first (z, x);
}
#undef FUNC_NAME

SCM_DEFINE (scm_array_quotient_scalar, "array:/scalar", 3, 0, 0,
	    (SCM z, SCM x, SCM c),
	    "")
#define FUNC_NAME s_scm_array_quotient_scalar
{
  double val;
  SCM_VALIDATE_DOUBLE_COPY (3, c, val);
  PROC2 (MAP, z, x, E (z) = E (x) / val);
  return scm_return_first (z, x);
}
#undef FUNC_NAME

SCM_DEFINE (scm_array_scalar_quotient, "array:scalar/", 3, 0, 0,
	    (SCM z, SCM c, SCM x),
	    "")
#define FUNC_NAME s_scm_array_scalar_quotient
{
  double val;
  SCM_VALIDATE_DOUBLE_COPY (2, c, val);
  PROC13 (MAP, z, x, E (z) = val / E (x));
  return scm_return_first (z, x);
}
#undef FUNC_NAME

SCM_DEFINE (scm_array_min_scalar, "array:min-scalar", 3, 0, 0,
	    (SCM z, SCM x, SCM c),
	    "")
#define FUNC_NAME s_scm_array_min_scalar
{
  double val;
  SCM_VALIDATE_DOUBLE_COPY (3, c, val);
  PROC2 (MAP, z, x, E (z) = (E (x) <= val ? E (x) : val))
  return scm_return_first (z, x);
}
#undef FUNC_NAME

SCM_DEFINE (scm_array_max_scalar, "array:max-scalar", 3, 0, 0,
	    (SCM z, SCM x, SCM c),
	    "")
#define FUNC_NAME s_scm_array_max_scalar
{
  double val;
  SCM_VALIDATE_DOUBLE_COPY (3, c, val);
  PROC2 (MAP, z, x, E (z) = (E (x) >= val ? E (x) : val))
  return scm_return_first (z, x);
}
#undef FUNC_NAME

SCM_DEFINE (scm_array_elementwise_sum, "array:.+", 3, 0, 0,
	    (SCM z, SCM x, SCM y),
	    "")
#define FUNC_NAME s_scm_array_elementwise_sum
{
  PROC3 (MAP, z, x, y, E (z) = E (x) + E (y));
  return scm_return_first (z, x, y);
}
#undef FUNC_NAME

SCM_DEFINE (scm_array_elementwise_difference, "array:.-", 3, 0, 0,
	    (SCM z, SCM x, SCM y),
	    "")
#define FUNC_NAME s_scm_array_elementwise_difference
{
  PROC3 (MAP, z, x, y, E (z) = E (x) - E (y));
  return scm_return_first (z, x, y);
}
#undef FUNC_NAME

SCM_DEFINE (scm_array_elementwise_product, "array:.*", 3, 0, 0,
	    (SCM z, SCM x, SCM y),
	    "")
#define FUNC_NAME s_scm_array_elementwise_product
{
  PROC3 (MAP, z, x, y, E (z) = E (x) * E (y));
  return scm_return_first (z, x, y);
}
#undef FUNC_NAME

SCM_DEFINE (scm_array_elementwise_quotient, "array:./", 3, 0, 0,
	    (SCM z, SCM x, SCM y),
	    "")
#define FUNC_NAME s_scm_array_elementwise_quotient
{
  PROC3 (MAP, z, x, y, E (z) = E (x) / E (y));
  return scm_return_first (z, x, y);
}
#undef FUNC_NAME

#define MUL_PREP1(POS, NAME)		\
  m1 = size1 = MAX_I (NAME) - MIN_I (NAME);	\
  n1 = MAX_J (NAME) - MIN_J (NAME)

#define MUL_PREP2(POS, NAME)					\
  SCM_ASSERT_RANGE (POS, NAME,					\
		    MAX_I (NAME) - MIN_I (NAME) == size1);	\
  size1 = MAX_J (NAME) - MIN_J (NAME)

#define MUL_PREP3 MUL_PREP2

SCM_DEFINE (scm_array_product, "array:*", 3, 0, 0,
	    (SCM z, SCM x, SCM y),
	    "")
#define FUNC_NAME s_scm_array_product
{
  int size1, m1, k1, n1;
  ARRAY_VARS (z);
  ARRAY_VARS (x);
  ARRAY_VARS (y);
  PREP_ARRAY (MUL, 1, z);
  PREP_ARRAY (MUL, 2, x);
  k1 = size1;
  PREP_ARRAY (MUL, 3, y);
  SCM_ASSERT_RANGE (3, y, size1 == n1);
  if (n1 == 0)
    {
      int zi, xi;
      double *EV (z) = DATA (z);
      double *EV (y) = DATA (y);
      int max_zi = m1 * INC_I (z);
      int max_xj = k1 * INC_J (x);
      for (zi = 0, xi = 0;
	   zi <= max_zi;
	   zi += INC_I (z), xi += INC_I (x))
	{
	  int xj, yi;
	  double *EV (x) = &DATA (x)[xi];
	  double sum = 0.0;
	  for (xj = 0, yi = 0;
	       xj <= max_xj;
	       xj += INC_J (x), yi += INC_I (y))
	    sum += EJ (x) * EI (y);
	  EI (z) = sum;
	}
    }
  else
    {
      int zi, xi;
      int max_zi = m1 * INC_I (z);
      int max_zj = n1 * INC_J (z);
      int max_xj = k1 * INC_J (x);
      for (zi = 0, xi = 0;
	   zi <= max_zi;
	   zi += INC_I (z), xi += INC_I (x))
	{
	  int xj, yi;
	  double *EV (z) = &DATA (z)[zi];
	  double *EV (x) = &DATA (x)[xi];
	  {
	    int zj;
	    for (zj = 0; zj <= max_zj; zj += INC_J (z))
	      EJ (z) = 0.0;
	  }
	  for (xj = 0, yi = 0;
	       xj <= max_xj;
	       xj += INC_J (x), yi += INC_I (y))
	    {
	      double x = EJ (x);
	      if (x != 0.0)
		{
		  int zj, yj;
		  double *EV (y) = &DATA (y)[yi];
		  for (zj = 0, yj = 0;
		       zj <= max_zj;
		       zj += INC_J (z), yj += INC_J (y))
		    EJ (z) += x * EJ (y);
		}
	    }
	}
    }
  POST_BODY (y);
  POST_BODY (x);
  POST_BODY (z);
  return scm_return_first (z, x, y);
}
#undef FUNC_NAME

SCM_DEFINE (scm_array_min, "array:min", 1, 0, 0,
	    (SCM x),
	    "")
#define FUNC_NAME s_scm_array_min
{
#ifdef INFINITY
  double val = INFINITY;
#else
  double val = HUGE;
#endif
  PROC1 (FOR, x, val = (E (x) < val ? E (x) : val))
  return scm_return_first (scm_make_real (val), x);
}
#undef FUNC_NAME

SCM_DEFINE (scm_array_max, "array:max", 1, 0, 0,
	    (SCM x),
	    "")
#define FUNC_NAME s_scm_array_max
{
#ifdef INFINITY
  double val = -INFINITY;
#else
  double val = -HUGE;
#endif
  PROC1 (FOR, x, val = (E (x) > val ? E (x) : val))
  return scm_return_first (scm_make_real (val), x);
}
#undef FUNC_NAME

SCM_DEFINE (scm_array_dot, "array:dot", 2, 0, 0,
	    (SCM x, SCM y),
	    "")
#define FUNC_NAME s_scm_array_dot
{
  double sum = 0.0;
  PROC2 (MAPI, x, y, sum += E (x) * E (y));
  return scm_return_first (scm_make_real (sum), x, y);
}
#undef FUNC_NAME

SCM_DEFINE (scm_array_add_outer_product_x, "array:add-outer-product!", 4, 0, 0,
	    (SCM z, SCM x, SCM y, SCM c),
	    "")
#define FUNC_NAME s_scm_array_product_scalar
{
  double val;
  SCM_VALIDATE_DOUBLE_COPY (4, c, val);
  PROC3 (MAPO, z, x, y, E (z) = E (z) + val * EI (x) * EJ (y));
  return scm_return_first (z, x);
}
#undef FUNC_NAME

SCM_DEFINE (scm_array_select_x, "array:select!", 3, 0, 0,
	    (SCM source, SCM mask, SCM dest),
	    "")
#define FUNC_NAME s_scm_array_select_x
{
  /*  SCM_VALIDATE_ */
  return SCM_UNSPECIFIED;
}
#undef FUNC_NAME

extern int scm_c_dgefa (double *a, int *lda, int *n, int *ipvt,
			int *info);

SCM_DEFINE (scm_array_lu, "array:lu", 4, 0, 0,
	    (SCM a, SCM l, SCM u, SCM p),
	    "")
#define FUNC_NAME s_scm_array_lu
{
  int isize1;
  scm_t_array_handle ahandle;
  scm_t_array_dim *adim;
  double *adata;
  scm_t_array_handle lhandle;
  scm_t_array_dim *ldim;
  double *ldata;
  scm_t_array_handle uhandle;
  scm_t_array_dim *udim;
  double *udata;
  int *pdata;
#ifndef SCM_UVECTOR_BASE
  scm_t_array_handle phandle;
  int psize, pinc;
#endif
  SCM_VALIDATE_2D_DARRAY_GET (1, a, &ahandle);
  adim = scm_array_handle_dims (&ahandle);
  isize1 = adim[0].ubnd - adim[0].lbnd;
  SCM_ASSERT_RANGE (1,
		    a,
		    adim[1].ubnd - adim[1].lbnd == isize1);
  adata = scm_array_handle_f64_writable_elements (&ahandle);
  SCM_VALIDATE_2D_DARRAY_GET (2, l, &lhandle);
  ldim = scm_array_handle_dims (&lhandle);
  SCM_ASSERT_RANGE (2,
		    l,
		    ldim[0].ubnd - ldim[0].lbnd == isize1
		    && ldim[1].ubnd - ldim[1].lbnd == isize1);
  ldata = scm_array_handle_f64_writable_elements (&lhandle);
  SCM_VALIDATE_2D_DARRAY_GET (3, u, &uhandle);
  udim = scm_array_handle_dims (&uhandle);
  SCM_ASSERT_RANGE (3,
		    u,
		    udim[0].ubnd - udim[0].lbnd == isize1
		    && udim[1].ubnd - udim[1].lbnd == isize1);
  udata = scm_array_handle_f64_writable_elements (&uhandle);
#ifdef SCM_UVECTOR_BASE
  SCM_ASSERT (SCM_NIMP (p) && SCM_TYP7 (p) == scm_tc7_ivect,
	      p, SCM_ARG4, FUNC_NAME);
  pdata = (int *) SCM_VELTS (p);
#else
  SCM_ASSERT (scm_is_true (scm_s32vector_p (p)), p, SCM_ARG4, FUNC_NAME);
  pdata = scm_s32vector_writable_elements (p, &phandle, &psize, &pinc);
#endif
  {
    int isize = isize1 + 1;
    int singp;
#if 0
    int i, j;
#endif
    memcpy (udata, adata, sizeof (double) * isize * isize);
    scm_c_dgefa (udata, &isize, &isize, pdata, &singp);
#if 0
    for (i = 0; i < isize; ++i)
      {
	for (j = 0; j < i; ++j)
	  ldata[
#endif
#ifndef SCM_UVECTOR_BASE
    scm_array_handle_release (&phandle);
#endif
    scm_array_handle_release (&uhandle);
    scm_array_handle_release (&lhandle);
    scm_array_handle_release (&ahandle);
    return scm_return_first (SCM_BOOL (singp), a, l, u, p);
  }
}
#undef FUNC_NAME

/*fixme* increment! What happens if both dimensions have inc != 1? */

extern int scm_c_dgesl(double *a, int *lda, int *n, int *ipvt,
		       double *b, int *job);
    
SCM_DEFINE (scm_array_solve, "array:solve", 5, 0, 0,
	    (SCM l, SCM u, SCM p, SCM b, SCM x),
	    "")
#define FUNC_NAME s_scm_array_solve
{
  int isize1;
  ARRAY_VARS (l);
  ARRAY_VARS (u);
  ARRAY_VARS (b);
  ARRAY_VARS (x);
  int *pdata;
#ifndef SCM_UVECTOR_BASE
  scm_t_array_handle phandle;
  int psize, pinc;
#endif
  SCM_VALIDATE_2D_DARRAY_GET (1, l, &lhandle);
  ldim = scm_array_handle_dims (&lhandle);
  isize1 = ldim[0].ubnd - ldim[0].lbnd;
  SCM_ASSERT_RANGE (1,
		    l,
		    ldim[1].ubnd - ldim[1].lbnd == isize1);
  ldata = scm_array_handle_f64_writable_elements (&lhandle);
  SCM_VALIDATE_2D_DARRAY_GET (2, u, &uhandle);
  udim = scm_array_handle_dims (&uhandle);
  SCM_ASSERT_RANGE (2,
		    u,
		    udim[0].ubnd - udim[0].lbnd == isize1
		    && udim[1].ubnd - udim[1].lbnd == isize1);
  udata = scm_array_handle_f64_writable_elements (&uhandle);
#ifdef SCM_UVECTOR_BASE
  SCM_ASSERT (SCM_NIMP (p) && SCM_TYP7 (p) == scm_tc7_ivect,
	      p, SCM_ARG3, FUNC_NAME);
  pdata = (int *) SCM_VELTS (p);
#else
  SCM_ASSERT (scm_is_true (scm_s32vector_p (p)), p, SCM_ARG3, FUNC_NAME);
  pdata = scm_s32vector_writable_elements (p, &phandle, &psize, &pinc);
#endif
  SCM_VALIDATE_2D_DARRAY_GET (4, b, &bhandle);
  bdim = scm_array_handle_dims (&bhandle);
  SCM_ASSERT_RANGE (4,
		    b,
		    bdim[0].ubnd - bdim[0].lbnd == isize1
		    && bdim[1].ubnd - bdim[1].lbnd == 0);
  bdata = scm_array_handle_f64_writable_elements (&bhandle);
  SCM_VALIDATE_2D_DARRAY_GET (5, x, &xhandle);
  xdim = scm_array_handle_dims (&xhandle);
  SCM_ASSERT_RANGE (5,
		    x,
		    xdim[0].ubnd - xdim[0].lbnd == isize1
		    && xdim[1].ubnd - xdim[1].lbnd == 0);
  xdata = scm_array_handle_f64_writable_elements (&xhandle);
  {
    int isize = isize1 + 1;
    int transp = 1;
#if 0
    int i, j;
#endif
    memcpy (xdata, bdata, sizeof (double) * isize);
    scm_c_dgesl (udata, &isize, &isize, pdata, xdata, &transp);
#if 0
    for (i = 0; i < isize; ++i)
      {
	for (j = 0; j < i; ++j)
	  ldata[];
      }
#endif
    scm_array_handle_release (&xhandle);
    scm_array_handle_release (&bhandle);
#ifndef SCM_UVECTOR_BASE
    scm_array_handle_release (&phandle);
#endif
    scm_array_handle_release (&uhandle);
    scm_array_handle_release (&lhandle);
    return scm_return_first (SCM_UNSPECIFIED, l, u, p, b, x);
  }
}
#undef FUNC_NAME

extern int scm_c_dgesvd (char *jobu, char *jobvt, int *m, int *n, 
			 double *a, int *lda, double *s, double *u,
			 int *ldu, double *vt, int *ldvt, double *work,
			 int *lwork, int *info,
			 size_t jobu_len, size_t jobvt_len);

SCM_DEFINE (scm_array_svd, "array:svd", 4, 0, 0,
	    (SCM a, SCM s, SCM ut, SCM v),
	    "")
#define FUNC_NAME s_scm_array_svd
{
  int m, n, k;
  scm_t_array_handle ahandle;
  scm_t_array_dim *adim;
  double *adata;
#ifndef SCM_UVECTOR_BASE
  scm_t_array_handle shandle;
  int ssize, sinc;
#endif
  double *sdata;
  scm_t_array_handle uthandle;
  scm_t_array_dim *utdim;
  double *utdata;
  scm_t_array_handle vhandle;
  scm_t_array_dim *vdim;
  double *vdata;
  
  SCM_VALIDATE_2D_DARRAY_GET (1, a, &ahandle);
  adim = scm_array_handle_dims (&ahandle);
  m = adim[0].ubnd - adim[0].lbnd + 1;
  n = adim[1].ubnd - adim[1].lbnd + 1;
  k = m < n ? m : n;
  adata = scm_array_handle_f64_writable_elements (&ahandle);

#ifdef SCM_UVECTOR_BASE
  SCM_ASSERT (SCM_NIMP (s) && SCM_TYP7 (s) == scm_tc7_dvect,
	      s, SCM_ARG2, FUNC_NAME);
  SCM_ASSERT_RANGE (2,
		    s,
		    SCM_UVECTOR_LENGTH (s) == k);
  sdata = (double *) SCM_VELTS (s);
#else
  SCM_ASSERT (scm_is_true (scm_f64vector_p (s)), s, SCM_ARG2, FUNC_NAME);
  sdata = scm_f64vector_writable_elements (s, &shandle, &ssize, &sinc);
  SCM_ASSERT_RANGE (2, s, ssize == k);
#endif
  
  SCM_VALIDATE_2D_DARRAY_GET (3, ut, &uthandle);
  utdim = scm_array_handle_dims (&uthandle);
  SCM_ASSERT_RANGE (3,
		    ut,
		    utdim[0].ubnd - utdim[0].lbnd + 1 == k
		    && utdim[1].ubnd - utdim[1].lbnd + 1 == m);
  utdata = scm_array_handle_f64_writable_elements (&uthandle);

  SCM_VALIDATE_2D_DARRAY_GET (4, v, &vhandle);
  vdim = scm_array_handle_dims (&vhandle);
  SCM_ASSERT_RANGE (4,
		    v,
		    vdim[0].ubnd - vdim[0].lbnd + 1 == k
		    && vdim[1].ubnd - vdim[1].lbnd + 1 == n);
  vdata = scm_array_handle_f64_writable_elements (&vhandle);
  {
    /* arbitrary size >= 1 */
    double *work = scm_gc_malloc (10 * sizeof (double), FUNC_NAME);
    int lwork = -1, info;
    /* query work size */
    scm_c_dgesvd ("A", "A", &m, &n,
		  adata, &m,
		  sdata,
		  utdata, &m,
		  vdata, &k,
		  work, &lwork,
		  &info,
		  1, 1);
    lwork = (int) *work;
    work = scm_gc_realloc (work, 10 * sizeof (double), lwork * sizeof (double),
			   FUNC_NAME);
    scm_c_dgesvd ("A", "A", &m, &n,
		  adata, &m,
		  sdata,
		  utdata, &m,
		  vdata, &k,
		  work, &lwork,
		  &info,
		  1, 1);
    scm_gc_free (work, lwork * sizeof (double), FUNC_NAME);
    if (info)
      SCM_MISC_ERROR ("DBDSQR did not converge", SCM_EOL);
    scm_array_handle_release (&vhandle);
    scm_array_handle_release (&uthandle);
#ifndef SCM_UVECTOR_BASE
    scm_array_handle_release (&shandle);
#endif
    scm_array_handle_release (&ahandle);
    return scm_return_first (SCM_UNSPECIFIED, a, s, ut, v);
  }
}
#undef FUNC_NAME

/*fixme* Should be broken out! */

static SCM scm_one;
SCM_SNARF_INIT(scm_one = scm_permanent_object (scm_make_real (1.0)));

static SCM scm_minus_one;
SCM_SNARF_INIT(scm_minus_one = scm_permanent_object (scm_make_real (-1.0)));

SCM_DEFINE (scm_sign, "$sign", 1, 0, 0,
	    (SCM sx),
	    "")
#define FUNC_NAME s_scm_sign
{
  double x;
  SCM_VALIDATE_DOUBLE_COPY (1, sx, x);
  if (x > 0.0)
    return scm_one;
  else if (x < 0.0)
    return scm_minus_one;
  else if (x == 0.0)
    return scm_flo0;
  else
    return sx; /* NaN */
}
#undef FUNC_NAME
#include <stdio.h> 
void
scm_init_math_matrix_2d_array (void *dummy)
{
  if (scm_sym_f64 == 0)
    {
#include "2d-array.x"
    }
}
