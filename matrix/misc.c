#include <math.h>

#include <libguile.h>

double
d_int (double *x)
{
  return (*x > 0) ? floor (*x) : - floor (- *x);
}

double
d_sign (double *x, double *s)
{
  double v = *x;
  if (*s >= 0)
    return v >= 0 ? v : -v;
  else
    return v >= 0 ? -v : v;
}

double pow_dd (double *, double *);

double
pow_dd (double *x, double *y)
{
  return pow (*x, *y);
}

double
d_mod (double *x, double *y)
{
  double xa, ya, z;
  if ((ya = *y) < 0.)
    ya = -ya;
  z = drem (xa = *x, ya);
  if (xa > 0)
    {
      if (z < 0)
	z += ya;
    }
  else if (z > 0)
    z -= ya;
  return z;
}

int
scm_c_xerbla (char *srname, int *arg, int len)
{
  static char buf[100];
  strncpy (buf, srname, len);
  buf[len] = '\0';
  scm_wrong_type_arg (buf, *arg, scm_makfrom0str ("<fortran arg>"));
  return 0;
}

int
scm_c_xermsg (char *librar,
	      char *subrou,
	      char *messg,
	      int *nerr,
	      int *level,
	      int librarlen,
	      int subroulen,
	      int messglen)
{
  static char subroubuf[100];
  static char messgbuf[100];
  strncpy (subroubuf, subrou, subroulen);
  subroubuf[subroulen] = '\0';
  strncpy (messgbuf, messg, messglen);
  messgbuf[messglen] = '\0';
  if (*level > 0)
    scm_misc_error (subroubuf, messgbuf, SCM_EOL);
  else
    {
      scm_puts ("Warning: ", scm_cur_errp);
      scm_puts (subroubuf, scm_cur_errp);
      scm_puts (": ", scm_cur_errp);
      scm_puts (messgbuf, scm_cur_errp);
      scm_newline (scm_cur_errp);
    }
  return 0;
}

static int error;

int
scm_c_xerclr ()
{
  /* Reset current error number */
  error = 0;
  return 0;
}

int
scm_c_xgetf (int *kontrl)
{
  *kontrl = error;
}

int
scm_c_xsetf (int *kontrl)
{
  error = *kontrl;
}
