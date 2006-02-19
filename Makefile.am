## Process this file with Automake to create Makefile.in

AUTOMAKE_OPTIONS = foreign

ACLOCAL = ./matrix-aclocal.sh

lib_LTLIBRARIES = libguile-math-constants.la libguile-math-matrix.la libguile-math-specfun.la libguile-math-learning.la

libguile_math_constants_la_SOURCES = constants.c constants.h
libguile_math_constants_la_LDFLAGS = -version-info 0:0 -export-dynamic

libguile_math_matrix_la_SOURCES = matrix.c matrix.h
libguile_math_matrix_la_LDFLAGS = -version-info 0:0 -export-dynamic
libguile_math_matrix_la_LIBADD = -Lmatrix -lguile-math-matrix-2d-array

libguile_math_specfun_la_SOURCES = specfun.c specfun.h
libguile_math_specfun_la_LDFLAGS = -version-info 0:0 -export-dynamic

libguile_math_learning_la_SOURCES = learning.c learning.h
libguile_math_learning_la_LDFLAGS = -version-info 0:0 -export-dynamic

BUILT_SOURCES = constants.x matrix.x specfun.x learning.x

modincludedir = $(includedir)/guile
modinclude_HEADERS = matrix.h specfun.h learning.h

subpkgdatadir = $(datadir)/guile/math
subpkgdata_DATA = matrix.scm constants.scm specfun.scm distributions.scm filter.scm learning.scm statistics.scm

EXTRA_DIST = $(subpkgdata_DATA) MATRIX-VERSION compat.h

SUFFIXES = .x
## We assume the user has already installed Guile.
SNARF=guile-snarf
.c.x:
	$(SNARF) $(DEFS) -I. $(INCLUDES) $(CPPFLAGS) $(CFLAGS) $< > $@

## Add -MG to make the .x magic work with auto-dep code.
MKDEP = gcc -M -MG $(DEFS) $(INCLUDES) $(CPPFLAGS) $(CFLAGS)

SUBDIRS = matrix
