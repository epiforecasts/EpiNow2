#ifndef EPINOW2_R_TO_R_HPP
#define EPINOW2_R_TO_R_HPP

/**
 * Growth rate from the reproduction number with a reverse-mode adjoint.
 *
 * Backs the Stan function `R_to_r(R, gt_rev_pmf, abs_tol)` declared in
 * inst/stan/functions/rt.stan.
 *
 * Notation: p is the generation time PMF, the reverse of gt_rev_pmf, with
 * p_k the weight of a gap of k = 0, ..., G - 1 days. The growth rate r is
 * the root of
 *   f(r; R, p) = R sum_k p_k exp(-r k) - 1.
 *
 * Forward. Newton's method on doubles, taking steps f / f_r until a step is
 * no larger than abs_tol in absolute value or 100 steps have been taken. The
 * value returned is r after the last step. f is convex and decreasing in r,
 * so Newton started below the root approaches it from below without
 * overshooting. The start is the largest of the lower bounds
 *   log(R) / m, with m = sum_k k p_k the mean generation time, which holds
 *     as sum_k p_k exp(-r k) >= exp(-r m), and
 *   (log(R) + log(p_k)) / k for each k > 0 with p_k > 0, which holds as
 *     sum_k p_k exp(-r k) >= p_k exp(-r k).
 * The second kind is close to the root for small R, where the root is far
 * below log(R) / m and Newton from there would need many steps. At the start
 * no p_k exp(-r k) exceeds 1 / R, and later steps only increase r.
 * Solving f = 0 by Newton's method follows Julia code from
 * https://github.com/CDCgov/Rt-without-renewal/blob/d6344cc6e451e3e6c4188e4984247f890ae60795/EpiAware/test/predictive_checking/fast_approx_for_r.jl
 * under Apache license 2.0, which starts from (R - 1) / (R m) and takes a
 * fixed number of steps.
 *
 * Reverse. The gradient is that of the value returned, which at a loose
 * tolerance differs from the gradient of the root by more than the value
 * differs from the root. It is computed by passing the adjoint back through
 * the Newton steps the forward pass took, in reverse order. A step maps
 *   r' = r + S0 / S1 - 1 / (R S1),
 * with S0 = sum_k p_k exp(-r k), S1 = sum_k k p_k exp(-r k) and
 * S2 = sum_k k^2 p_k exp(-r k) at r, so that
 *   dr'/dr   = S2 (R S0 - 1) / (R S1^2),
 *   dr'/dR   = 1 / (R^2 S1),
 *   dr'/dp_k = exp(-r k) (S1 - k (S0 - 1 / R)) / S1^2.
 * The start log(R) / m has
 *   dr/dR = 1 / (R m),  dr/dp_k = -k r / m,
 * and the start (log(R) + log(p_j)) / j has
 *   dr/dR = 1 / (R j),  dr/dp_j = 1 / (j p_j).
 *
 * Either of R and gt_rev_pmf may be var or double; only the gradients of
 * var inputs are computed. As with convolve_with_rev_pmf(), the function
 * lives in namespace epinow2 and is made visible in stan::math.
 */

#include <stan/math.hpp>
#include <cmath>
#include <ostream>

namespace epinow2 {
namespace internal {

/**
 * Sums used by the Newton step and the gradient.
 *
 * Computes S0 = sum_k p_k exp(-r k), S1 = sum_k k p_k exp(-r k) and
 * optionally S2 = sum_k k^2 p_k exp(-r k), with p_k = g[G - 1 - k].
 *
 * @param r Growth rate.
 * @param g Reversed generation time PMF.
 * @param s0 Set to S0.
 * @param s1 Set to S1.
 * @param s2 If not null, set to S2.
 * @param e If not null, set to exp(-r k) in e[G - 1 - k].
 */
inline void R_to_r_sums(double r, const Eigen::VectorXd& g, double& s0,
                        double& s1, double* s2 = nullptr,
                        Eigen::VectorXd* e = nullptr) {
  const int G = g.size();
  s0 = 0.0;
  s1 = 0.0;
  double s2_sum = 0.0;
  for (int k = 0; k < G; ++k) {
    const double p = g(G - 1 - k);
    const double ek = std::exp(-r * k);
    if (e) {
      (*e)(G - 1 - k) = ek;
    }
    // Far below zero exp(-r k) overflows, and a day without mass would add
    // 0 * Inf = NaN to sums it contributes nothing to.
    if (p == 0) {
      continue;
    }
    s0 += p * ek;
    s1 += p * k * ek;
    s2_sum += p * k * k * ek;
  }
  if (s2) {
    *s2 = s2_sum;
  }
}

/** Mean of the generation time, sum_k k p_k with p_k = g[G - 1 - k]. */
inline double R_to_r_mean_gt(const Eigen::VectorXd& g) {
  const int G = g.size();
  double mean_gt = 0.0;
  for (int k = 0; k < G; ++k) {
    mean_gt += g(G - 1 - k) * k;
  }
  return mean_gt;
}

/**
 * Starting value of the Newton solver, below the root.
 *
 * @param R Reproduction number.
 * @param g Reversed generation time PMF.
 * @param j Set to the k of the bound (log(R) + log(p_k)) / k used as the
 *   start, or to 0 where the start is log(R) / m.
 * @return The starting value.
 */
inline double R_to_r_start(double R, const Eigen::VectorXd& g, int& j) {
  const int G = g.size();
  const double log_R = std::log(R);
  double r = log_R / R_to_r_mean_gt(g);
  j = 0;
  for (int k = 1; k < G; ++k) {
    const double p = g(G - 1 - k);
    if (p > 0) {
      const double bound = (log_R + std::log(p)) / k;
      if (bound > r) {
        r = bound;
        j = k;
      }
    }
  }
  return r;
}

/** Maximum number of Newton steps taken by R_to_r_newton(). */
constexpr int R_to_r_max_steps = 100;

/**
 * Solve for the growth rate by Newton's method on doubles.
 *
 * @param R Reproduction number.
 * @param g Reversed generation time PMF.
 * @param abs_tol Stop once a step is no larger than this in absolute value.
 * @param iterates If not null, set to the starting value and the value after
 *   each step, so it needs space for R_to_r_max_steps + 1 values.
 * @param n_steps If not null, set to the number of steps taken.
 * @param start If not null, set to the j of R_to_r_start().
 * @return The growth rate after the last step.
 */
inline double R_to_r_newton(double R, const Eigen::VectorXd& g,
                            double abs_tol, double* iterates = nullptr,
                            int* n_steps = nullptr, int* start = nullptr) {
  int j;
  double r = R_to_r_start(R, g, j);
  if (start) {
    *start = j;
  }
  double step = abs_tol + 1;
  int i = 0;
  if (iterates) {
    iterates[0] = r;
  }
  for (; i < R_to_r_max_steps && std::abs(step) > abs_tol; ++i) {
    double s0, s1;
    R_to_r_sums(r, g, s0, s1);
    step = (R * s0 - 1) / (-R * s1);
    r -= step;
    if (iterates) {
      iterates[i + 1] = r;
    }
  }
  if (n_steps) {
    *n_steps = i;
  }
  return r;
}

}  // namespace internal

/**
 * Estimate the growth rate r from the reproduction number R.
 *
 * The last argument is the output stream of the Stan calling convention,
 * which is not used.
 *
 * @param R Reproduction number (var or double).
 * @param gt_rev_pmf Reversed generation time PMF (var or double).
 * @param abs_tol Absolute tolerance of the Newton solver (double).
 * @return The growth rate r.
 */
template <typename T0, typename T1,
          stan::require_stan_scalar_t<T0>* = nullptr,
          stan::require_eigen_col_vector_t<T1>* = nullptr>
inline stan::return_type_t<T0, T1> R_to_r(const T0& R, const T1& gt_rev_pmf,
                                          const double& abs_tol,
                                          std::ostream* /* pstream__ */) {
  using stan::arena_t;
  using stan::math::value_of;
  using stan::math::var;
  constexpr bool R_var = stan::is_var<T0>::value;
  constexpr bool g_var = stan::is_var<stan::value_type_t<T1>>::value;
  const double R_d = value_of(R);
  if constexpr (!R_var && !g_var) {
    return internal::R_to_r_newton(R_d, value_of(gt_rev_pmf), abs_tol);
  } else {
    arena_t<Eigen::Matrix<stan::value_type_t<T1>, -1, 1>> g_a = gt_rev_pmf;
    arena_t<Eigen::VectorXd> g_val = value_of(g_a);
    arena_t<Eigen::VectorXd> iterates(internal::R_to_r_max_steps + 1);
    int n_steps = 0;
    int start = 0;
    const double r = internal::R_to_r_newton(
        R_d, g_val, abs_tol, iterates.data(), &n_steps, &start);
    var res(r);
    T0 R_v = R;
    stan::math::reverse_pass_callback([=]() mutable {
      const int G = g_val.size();
      double rbar = res.adj();
      double Rbar = 0.0;
      Eigen::VectorXd gbar = Eigen::VectorXd::Zero(g_var ? G : 0);
      Eigen::VectorXd e(g_var ? G : 0);
      for (int i = n_steps - 1; i >= 0; --i) {
        double s0, s1, s2;
        internal::R_to_r_sums(iterates(i), g_val, s0, s1, &s2,
                              g_var ? &e : nullptr);
        const double s1_sq = s1 * s1;
        if constexpr (R_var) {
          Rbar += rbar / (R_d * R_d * s1);
        }
        if constexpr (g_var) {
          const double c = s0 - 1 / R_d;
          for (int k = 0; k < G; ++k) {
            const double term = rbar * e(G - 1 - k) * (s1 - k * c) / s1_sq;
            // On a day without mass far outside the support this overflows;
            // its adjoint stays zero, so that an upstream partial of zero,
            // as from a PMF padded with zeros, does not give 0 * Inf = NaN.
            if (g_val(G - 1 - k) == 0 && !std::isfinite(term)) {
              continue;
            }
            gbar(G - 1 - k) += term;
          }
        }
        rbar *= s2 * (R_d * s0 - 1) / (R_d * s1_sq);
      }
      if (start == 0) {
        const double mean_gt = internal::R_to_r_mean_gt(g_val);
        if constexpr (R_var) {
          Rbar += rbar / (R_d * mean_gt);
        }
        if constexpr (g_var) {
          for (int k = 0; k < G; ++k) {
            gbar(G - 1 - k) -= rbar * k * iterates(0) / mean_gt;
          }
        }
      } else {
        if constexpr (R_var) {
          Rbar += rbar / (R_d * start);
        }
        if constexpr (g_var) {
          gbar(G - 1 - start) += rbar / (start * g_val(G - 1 - start));
        }
      }
      if constexpr (R_var) {
        R_v.adj() += Rbar;
      }
      if constexpr (g_var) {
        g_a.adj() += gbar;
      }
    });
    return res;
  }
}

}  // namespace epinow2

namespace stan {
namespace math {
using ::epinow2::R_to_r;
}  // namespace math
}  // namespace stan

#endif
