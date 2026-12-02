// stanli cannot use the C++ header, so it finds this definition before
// the declaration in functions/cpp/convolve_with_rev_pmf.stan.
#include reference/convolve.stan

vector convolve_with_rev_pmf(vector x, vector y, int len) {
  return convolve_with_rev_pmf_stan(x, y, len);
}
