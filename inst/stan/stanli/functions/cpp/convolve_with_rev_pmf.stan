// Definition of convolve_with_rev_pmf() for the stanli backend, which cannot use the C++
// implementation the other backends get from the package header. stanli
// finds this file before functions/cpp/convolve_with_rev_pmf.stan, which only declares
// the function, because inst/stan/stanli comes first on its include path.
#include reference/convolve.stan

vector convolve_with_rev_pmf(vector x, vector y, int len) {
  return convolve_with_rev_pmf_stan(x, y, len);
}
