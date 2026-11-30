// Gaussian process components (approximate Hilbert space Gaussian processes,
// see functions/gaussian_process.stan), each with a basis sized to its own
// free window
int<lower = 0> n_gp_components;
array[n_gp_components] int<lower = 1> gp_alpha_id; // parameter id of magnitude
array[n_gp_components] int<lower = 1> gp_rho_id; // parameter id of lengthscale
array[n_gp_components] int<lower = 1> gp_n_free; // free window
// 1 if the Gaussian process acts on first differences, 0 if on the level
array[n_gp_components] int<lower = 0, upper = 1> gp_diff;
array[n_gp_components] int<lower = 1> gp_M; // number of basis functions
array[n_gp_components] real<lower = 0> gp_boundary_scale; // boundary factor
array[n_gp_components] int<lower = 0> gp_kernel; // 0 SE, 1 periodic, 2 Matern
array[n_gp_components] real gp_nu; // smoothness of the Matern kernel
array[n_gp_components] real<lower = 0> gp_w0; // periodic kernel frequency
