/* classes: h_files */

#ifndef MATRIXH
#define MATRIXH
/*	Copyright (C) 1998, 1999, 2000, 2001, 2002 Free Software Foundation, Inc.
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

extern SCM scm_matrix_init (SCM matrix_class);
extern SCM scm_alloc_matrix (int bin);
extern SCM scm_c_make_matrix (int r, int c);
extern SCM scm_make_matrix (SCM rows, SCM cols);
extern SCM scm_matrix_sum_scalar (SCM x, SCM c);

extern void scm_init_math_matrix (void *);

#endif /* MATRIXH */
