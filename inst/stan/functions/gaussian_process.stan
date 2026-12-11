/**
 * These functions implement approximate Gaussian processes for Stan using
 * Hilbert space methods. The functions are based on the following:
 * - https://avehtari.github.io/casestudies/Motorcycle/motorcycle_gpcourse.html (Section 4)
 * - https://doi.org/10.1007/s11222-022-10167-2
 */

/**
  * Spectral density for Exponentiated Quadratic kernel
  *
  * @param alpha Scaling parameter
  * @param rho Length scale parameter
  * @param L Length of the interval
  * @param M Number of basis functions
  * @return A vector of spectral densities
  *
  * @ingroup estimates_smoothing
  */
vector diagSPD_EQ(real alpha, real rho, real L, int M) {
  vector[M] indices = linspaced_vector(M, 1, M);
  real factor = alpha * sqrt(sqrt(2 * pi()) * rho);
  real exponent = -0.25 * (rho * pi() / 2 / L)^2;
  return factor * exp(exponent * square(indices));
}

/**
  * Squared spectral indices shared by the Matern kernels
  *
  * Returns `square(pi() / (2 * L) * linspaced_vector(M, 1, M))`, the term that
  * appears in the denominator of every Matern spectral density. The
  * `linspaced_vector()` call uses data-only bounds and is scaled afterwards so
  * the function compiles under the data-only argument constraint in older Stan
  * versions (e.g. the one shipped with rstan).
  *
  * @param M Number of basis functions
  * @param L Length of the interval
  * @return A vector of squared spectral indices
  *
  * @ingroup estimates_smoothing
  */
vector matern_indices(int M, real L) {
  vector[M] indices = linspaced_vector(M, 1, M);
  return square(pi() / (2 * L) * indices);
}

/**
  * Spectral density for 1/2 Matern (Ornstein-Uhlenbeck) kernel
  *
  * @param alpha Scaling parameter
  * @param rho Length scale parameter
  * @param L Length of the interval
  * @param M Number of basis functions
  * @return A vector of spectral densities
  *
  * @ingroup estimates_smoothing
  */
vector diagSPD_Matern12(real alpha, real rho, real L, int M) {
  vector[M] denom = 1 / rho + rho * matern_indices(M, L);
  return alpha * sqrt(2 ./ denom);
}

/**
  * Spectral density for 3/2 Matern kernel
  *
  * @param alpha Scaling parameter
  * @param rho Length scale parameter
  * @param L Length of the interval
  * @param M Number of basis functions
  * @return A vector of spectral densities
  *
  * @ingroup estimates_smoothing
  */
vector diagSPD_Matern32(real alpha, real rho, real L, int M) {
  real factor = 2 * alpha * (sqrt(3) / rho)^1.5;
  vector[M] denom = 3 / square(rho) + matern_indices(M, L);
  return factor ./ denom;
}

/**
  * Spectral density for 5/2 Matern kernel
  *
  * @param alpha Scaling parameter
  * @param rho Length scale parameter
  * @param L Length of the interval
  * @param M Number of basis functions
  * @return A vector of spectral densities
  *
  * @ingroup estimates_smoothing
  */
vector diagSPD_Matern52(real alpha, real rho, real L, int M) {
  real factor = 16 * pow(sqrt(5) / rho, 5);
  vector[M] denom = 3 * pow(5 / square(rho) + matern_indices(M, L), 3);
  return alpha * sqrt(factor ./ denom);
}

/**
  * Spectral density for periodic kernel
  *
  * @param alpha Scaling parameter
  * @param rho Length scale parameter
  * @param M Number of basis functions
  * @return A vector of spectral densities
  *
  * @ingroup estimates_smoothing
  */
vector diagSPD_Periodic(real alpha, real rho, int M) {
  real a = inv_square(rho);
  vector[M] indices = linspaced_vector(M, 1, M);
  vector[M] q = exp(
    log(alpha) + 0.5 *
      (log(2) - a + to_vector(log_modified_bessel_first_kind(indices, a)))
  );
  return append_row(q, q);
}

/**
  * Basis functions for Gaussian Process
  *
  * @param N Number of data points
  * @param M Number of basis functions
  * @param L Length of the interval
  * @param x Vector of input data
  * @return A matrix of basis functions
  *
  * @ingroup estimates_smoothing
  */
matrix PHI(int N, int M, real L, vector x) {
  row_vector[M] k = linspaced_row_vector(M, 1, M);
  matrix[N, M] phi = sin((pi() / (2 * L) * (x + L)) * k) / sqrt(L);
  return phi;
}

/**
  * Basis functions for periodic Gaussian Process
  *
  * @param N Number of data points
  * @param M Number of basis functions
  * @param w0 Fundamental frequency
  * @param x Vector of input data
  * @return A matrix of basis functions
  *
  * @ingroup estimates_smoothing
  */
matrix PHI_periodic(int N, int M, real w0, vector x) {
  row_vector[M] k = linspaced_row_vector(M, 1, M);
  matrix[N, M] w0xk = (w0 * x) * k;
  return append_col(cos(w0xk), sin(w0xk));
}

/**
  * Setup approximate Gaussian process
  *
  * @param M Number of basis functions
  * @param L Length of the interval
  * @param dimension Dimension of the process
  * @param is_periodic Indicator if the process is periodic
  * @param w0 Fundamental frequency for periodic process
  * @return A matrix of basis functions
  *
  * @ingroup estimates_smoothing
  */
matrix setup_gp(int M, real L, int dimension, int is_periodic, real w0) {
  vector[dimension] x = linspaced_vector(dimension, 1, dimension);
  x = 2 * (x - mean(x)) / (max(x) - 1);
  if (is_periodic) {
    return PHI_periodic(dimension, M, w0, x);
  } else {
    return PHI(dimension, M, L, x);
  }
}

/**
  * Rescale the Gaussian process lengthscale to the basis function inputs
  *
  * The inputs are rescaled to [-1, 1] in `setup_gp()`, so the lengthscale is
  * divided by the half-range of the time points.
  *
  * @param rho Length scale parameter (in days)
  * @param dimension Dimension of the process
  * @return The rescaled length scale
  *
  * @ingroup estimates_smoothing
  */
real rescale_gp_lengthscale(real rho, int dimension) {
  return 2 * rho / max(dimension - 1, 1);
}

/**
  * Spectral density of a Gaussian process kernel at the basis functions
  *
  * The approximate Gaussian process is its basis times the product of this
  * density and the basis coefficients.
  *
  * @param M Number of basis functions
  * @param L Length of the interval
  * @param alpha Scaling parameter
  * @param rho Length scale parameter
  * @param type Type of kernel (0: SE, 1: Periodic, 2: Matern)
  * @param nu Smoothness parameter for Matern kernel
  * @return The spectral density at each basis function
  *
  * @ingroup estimates_smoothing
  */
vector gp_spectral_density(int M, real L, real alpha, real rho, int type,
                           real nu) {
  if (type == 1) {
    return diagSPD_Periodic(alpha, rho, M);
  } else if (type == 2) {
    if (nu == 0.5) {
      return diagSPD_Matern12(alpha, rho, L, M);
    } else if (nu == 1.5) {
      return diagSPD_Matern32(alpha, rho, L, M);
    } else if (nu == 2.5) {
      return diagSPD_Matern52(alpha, rho, L, M);
    }
    reject("nu must be one of 0.5, 1.5, or 2.5; found nu=", nu);
  }
  return diagSPD_EQ(alpha, rho, L, M);
}

/**
 * Number of time points a Gaussian process is evaluated at
 *
 * On first differences it is evaluated at the increments, one fewer than the
 * time points.
 *
 * @param n_free Window over which the Gaussian process varies
 * @param diff 1 if the Gaussian process acts on first differences, 0 if not
 * @return The number of evaluation points
 *
 * @ingroup estimates_smoothing
 */
int gp_noise_points(int n_free, int diff) {
  return diff == 1 ? n_free - 1 : n_free;
}

/**
 * Number of basis coefficients of each Gaussian process
 *
 * The periodic basis has a cosine and a sine per basis function.
 *
 * @param gp_kernel Kernel of each Gaussian process (1 = periodic)
 * @param gp_M Number of basis functions of each Gaussian process
 * @return The number of coefficients of each Gaussian process
 *
 * @ingroup estimates_smoothing
 */
array[] int gp_coefficients(array[] int gp_kernel, array[] int gp_M) {
  int n = num_elements(gp_M);
  array[n] int n_coef;
  for (p in 1:n) {
    n_coef[p] = gp_kernel[p] == 1 ? 2 * gp_M[p] : gp_M[p];
  }
  return n_coef;
}

/**
 * Basis of the deviation of a Gaussian process
 *
 * On first differences the deviation is the cumulative sum of the increments
 * from zero. Because the sum is linear in the coefficients, it is applied once
 * to the rows of the basis.
 *
 * @param n_free Window over which the Gaussian process varies
 * @param diff 1 if the Gaussian process acts on first differences, 0 if not
 * @param M Number of basis functions
 * @param L Boundary scale
 * @param is_periodic 1 for the periodic kernel
 * @param w0 Fundamental frequency of the periodic kernel
 * @return A basis with a row per time point of the free window
 *
 * @ingroup estimates_smoothing
 */
matrix gp_dev_basis(int n_free, int diff, int M, real L, int is_periodic,
                    real w0) {
  int n_points = gp_noise_points(n_free, diff);
  matrix[n_points, is_periodic ? 2 * M : M] phi = setup_gp(
    M, L, n_points, is_periodic, w0
  );
  if (diff == 0) {
    return phi;
  }
  matrix[n_free, cols(phi)] basis = rep_matrix(0, n_free, cols(phi));
  for (i in 2:n_free) {
    basis[i] = basis[i - 1] + phi[i - 1];
  }
  return basis;
}

/**
 * Basis of all Gaussian processes
 *
 * Places the basis of each Gaussian process (see `gp_dev_basis()`) on the
 * diagonal of one matrix, so that `gp_devs()` needs a single product.
 *
 * @param gp_n_free Free window of each Gaussian process
 * @param gp_diff 1 if a Gaussian process acts on first differences
 * @param gp_n_coef Number of basis coefficients of each Gaussian process
 * @param gp_M Number of basis functions of each Gaussian process
 * @param gp_boundary_scale Boundary scale of each Gaussian process
 * @param gp_kernel Kernel of each Gaussian process (1 = periodic)
 * @param gp_w0 Fundamental frequency of each periodic Gaussian process
 * @return A matrix with a row per free time point and a column per basis
 *   coefficient of each Gaussian process
 *
 * @ingroup estimates_smoothing
 */
matrix build_gp_basis(array[] int gp_n_free, array[] int gp_diff,
                      array[] int gp_n_coef, array[] int gp_M,
                      array[] real gp_boundary_scale, array[] int gp_kernel,
                      array[] real gp_w0) {
  int n_row = sum(gp_n_free);
  int n_col = sum(gp_n_coef);
  matrix[n_row, n_col] basis = rep_matrix(0, n_row, n_col);
  int row = 0;
  int col = 0;
  for (p in 1:num_elements(gp_n_free)) {
    basis[(row + 1):(row + gp_n_free[p]), (col + 1):(col + gp_n_coef[p])] =
      gp_dev_basis(
        gp_n_free[p], gp_diff[p], gp_M[p], gp_boundary_scale[p],
        gp_kernel[p] == 1, gp_w0[p]
      );
    row += gp_n_free[p];
    col += gp_n_coef[p];
  }
  return basis;
}

/**
 * Deviations of all Gaussian process components, stacked
 *
 * The bases sit on the diagonal of one matrix (see `build_gp_basis()`). All
 * deviations are then one product of that matrix with the spectral densities
 * times the coefficients.
 *
 * @param eta Basis coefficients of all components, stacked
 * @param alpha Magnitude of each Gaussian process
 * @param rho Lengthscale of each Gaussian process
 * @param basis Basis of all Gaussian processes (see `build_gp_basis()`)
 * @param gp_n_free Free window of each Gaussian process
 * @param gp_diff 1 if a Gaussian process acts on first differences
 * @param gp_n_coef Number of basis coefficients of each Gaussian process
 * @param gp_M Number of basis functions of each Gaussian process
 * @param gp_boundary_scale Boundary scale of each Gaussian process
 * @param gp_kernel Kernel of each Gaussian process (0: SE, 1: periodic, 2:
 *   Matern)
 * @param gp_nu Matern smoothness of each Gaussian process
 * @return The deviation of each Gaussian process over its free window,
 *   stacked
 *
 * @ingroup estimates_smoothing
 */
vector gp_devs(vector eta, vector alpha, vector rho, matrix basis,
               array[] int gp_n_free, array[] int gp_diff,
               array[] int gp_n_coef, array[] int gp_M,
               array[] real gp_boundary_scale, array[] int gp_kernel,
               array[] real gp_nu) {
  int n_gp = num_elements(gp_n_coef);
  // an empty matrix product still allocates and registers a gradient
  if (n_gp == 0) {
    return rep_vector(0, 0);
  }
  vector[sum(gp_n_coef)] spd;
  int pos = 0;
  for (p in 1:n_gp) {
    real ls = rescale_gp_lengthscale(
      rho[p], gp_noise_points(gp_n_free[p], gp_diff[p])
    );
    spd[(pos + 1):(pos + gp_n_coef[p])] = gp_spectral_density(
      gp_M[p], gp_boundary_scale[p], alpha[p], ls, gp_kernel[p], gp_nu[p]
    );
    pos += gp_n_coef[p];
  }
  return basis * (spd .* eta);
}

/**
  * Priors for Gaussian process (excluding length scale)
  *
  * @param eta Vector of noise terms
  *
  * @ingroup estimates_smoothing
  */
void gaussian_process_lp(vector eta) {
  eta ~ std_normal();
}

