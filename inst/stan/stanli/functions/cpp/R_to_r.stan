// Pure Stan definition for stanli, which cannot use the C++ header.

/**
 * Helper function for calculating r from R using Newton's method
 *
 * This function performs a single Newton step in the iterative calculation
 * of the growth rate r from the reproduction number R.
 *
 * Code is based on Julia code from
 * https://github.com/CDCgov/Rt-without-renewal/blob/d6344cc6e451e3e6c4188e4984247f890ae60795/EpiAware/test/predictive_checking/fast_approx_for_r.jl
 * under Apache license 2.0.
 *
 * @param R Reproduction number
 * @param r Current estimate of the growth rate
 * @param pmf Generation time probability mass function (first index: 0)
 * @return The Newton step for updating r
 */
real R_to_r_newton_step(real R, real r, vector pmf) {
  real f = 0;
  real fprime = 0;
  // Days without mass are skipped: for small R, exp(-r k) overflows there,
  // and 0 * Inf would make the step NaN.
  for (i in 1:num_elements(pmf)) {
    if (pmf[i] > 0) {
      real term = pmf[i] * exp(-r * (i - 1));
      f += term;
      fprime += (i - 1) * term;
    }
  }
  return (R * f - 1) / (-R * fprime);
}

real R_to_r(real R, vector gt_rev_pmf, data real abs_tol) {
  int gt_len = num_elements(gt_rev_pmf);
  vector[gt_len] gt_pmf = reverse(gt_rev_pmf);
  real mean_gt = dot_product(gt_pmf, linspaced_vector(gt_len, 0, gt_len - 1));
  real r = log(R) / mean_gt;
  for (k in 1:(gt_len - 1)) {
    if (gt_pmf[k + 1] > 0) {
      real bound = (log(R) + log(gt_pmf[k + 1])) / k;
      if (bound > r) {
        r = bound;
      }
    }
  }
  real step = abs_tol + 1;
  int n = 0;
  while (n < 100 && abs(step) > abs_tol) {
    step = R_to_r_newton_step(R, r, gt_pmf);
    r -= step;
    n += 1;
  }

  return(r);
}
