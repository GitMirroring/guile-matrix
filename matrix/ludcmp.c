/* Numerical recipes in C, page 46
 */
void
ludcmp (float **a, int n, int *indx, float *d)
{
  int i, imax, j, k;
  float big, dum, sum, temp;
  float *vv;

  vv = vector (1, n);
  *d = 1.0;
  for (i = 1; i <= n; j++)
    {
      big = 0.0;
      for (j = 1; j <=n; j++)
