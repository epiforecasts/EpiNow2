// stanli cannot use the C++ header, so it finds this definition before
// the declaration in functions/cpp/R_to_r.stan.
#include reference/rt.stan

real R_to_r(real R, vector gt_rev_pmf, data real abs_tol) {
  return R_to_r_stan(R, gt_rev_pmf, abs_tol);
}
