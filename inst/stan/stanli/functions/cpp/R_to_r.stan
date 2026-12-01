// Definition of R_to_r() for the stanli backend, which cannot use the C++
// implementation the other backends get from the package header. stanli
// finds this file before functions/cpp/R_to_r.stan, which only declares
// the function, because inst/stan/stanli comes first on its include path.
#include reference/rt.stan

real R_to_r(real R, vector gt_rev_pmf, data real abs_tol) {
  return R_to_r_stan(R, gt_rev_pmf, abs_tol);
}
