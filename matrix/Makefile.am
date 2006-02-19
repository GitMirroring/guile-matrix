# Process this file with Automake to create Makefile.in

AUTOMAKE_OPTIONS = foreign

lib_LTLIBRARIES = libguile-math-matrix-2d-array.la

libguile_math_matrix_2d_array_la_SOURCES = 2d-array.c 2d-array.h \
  dgefa.c daxpy.c dscal.c idamax.c dgemm.c dger.c \
  drot.c dswap.c dgemv.c dcopy.c dtrmm.c dtrmv.c dnrm2.c \
  dgesl.c ddot.c dgesvd.c s_cat.c s_copy.c s_cmp.c pow_di.c \
  dlamc1.c dlamc2.c dlamc3.c dlamc4.c dlamc5.c dlamch.c \
  dlange.c dlascl.c dlassq.c dgebrd.c dgelqf.c dgeqrf.c dlacpy.c \
  dlaset.c dbdsqr.c dorgbr.c dormbr.c dormlq.c dormqr.c dorglq.c dorgqr.c \
  dgebd2.c dlabrd.c dlarfb.c dlarft.c dgelq2.c dgeqr2.c dorg2r.c \
  dorm2r.c dorml2.c dlasr.c dlas2.c dlasq1.c dlasv2.c dlartg.c \
  dlarf.c dlarfg.c dlasq2.c dlasrt.c \
  dlasq3.c dlasq4.c dlasq5.c dlasq6.c dlapy2.c dorgl2.c \
  ilaenv.c ieeeck.c lsame.c \
  dbetai.c dlbeta.c d1mach.c machar.c \
  dgamma.c initds.c dgamlm.c \
  misc.c \
  dlnrel.c dcsevl.c d9lgmc.c dlngam.c \
  dgamit.c dgamr.c d9gmit.c d9lgit.c d9lgic.c dlgams.c \
  computer.c ../compat.c

UNOCOMPILE = $(patsubst -O%, , $(LTCOMPILE))

machar.lo: $(srcdir)/machar.c
	$(UNOCOMPILE) -DDP -c -o $@ `test -f $< || echo '$(srcdir)/'`$<

libguile_math_matrix_2d_array_la_LDFLAGS = -version-info 0:0 -export-dynamic
BUILT_SOURCES = 2d-array.x computer.x

include_HEADERS = 

modincludedir = $(includedir)/guile
modinclude_HEADERS = 2d-array.h computer.h

subpkgdatadir = $(datadir)/guile/math/matrix
subpkgdata_DATA = uarray.scm 2d-array.scm plot.scm compat.scm

EXTRA_DIST = $(subpkgdata_DATA)

SUFFIXES = .x
## We assume the user has already installed Guile.
SNARF=guile-snarf
.c.x:
	$(SNARF) $(DEFS) -I. $(INCLUDES) $(CPPFLAGS) $(CFLAGS) $< > $@

## Add -MG to make the .x magic work with auto-dep code.
MKDEP = gcc -M -MG $(DEFS) $(INCLUDES) $(CPPFLAGS) $(CFLAGS)
