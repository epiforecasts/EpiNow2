/**
 * Convolve a vector with a reversed probability mass function.
 *
 * This function performs a discrete convolution of two vectors, where the
 * second vector is assumed to be an already reversed probability mass
 * function. It is implemented in C++, with a hand-written gradient, in
 * `inst/include/epinow2/convolve_with_rev_pmf.hpp`, which gives the maths.
 *
 * @param x The input vector to be convolved.
 * @param y The already reversed probability mass function vector.
 * @param len The desired length of the output vector.
 * @return A vector of length `len` containing the convolution result.
 * @throws If `len` is longer than the full convolution (n + D - 1) or
 * shorter than `x`.
 *
 * @par Example
 * `convolve_with_rev_pmf({1, 2, 3, 4}, {0.5, 0.5}, 5)` convolves `x` with a
 * reversed two-day uniform delay, returning
 * `{0.5, 1.5, 2.5, 3.5, 2.0}`.
 *
 * @ingroup convolution_functions
 */
vector convolve_with_rev_pmf(vector x, vector y, int len);
