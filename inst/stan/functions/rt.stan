/**
 * Reproduction Number (Rt) Functions
 *
 * This group of functions handles the calculation, updating, and conversion of
 * reproduction numbers in the model. The reproduction number represents the average
 * number of secondary infections caused by a single infected individual.
 *
 * @ingroup rt_estimation
 */

/**
 * Prior on the initial infections of the renewal model
 *
 * @param initial_infections_scale Array of initial infection values
 * @param cases Array of observed case counts
 * @param initial_infections_guess Initial guess for infections based on cases
 *
 * @ingroup rt_estimation
 */
void rt_lp(array[] real initial_infections_scale, array[] int cases,
           real initial_infections_guess) {
  initial_infections_scale ~ normal(initial_infections_guess, 2);
}

#include functions/cpp/R_to_r.stan
