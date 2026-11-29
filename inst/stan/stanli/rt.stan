// Definition of R_to_r() for the stanli backend, which cannot use the C++
// implementation the other backends get from the package header.
#include reference/rt.stan

real R_to_r(real R, vector gt_rev_pmf, data real abs_tol) {
  return R_to_r_stan(R, gt_rev_pmf, abs_tol);
}
