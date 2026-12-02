/**
 * Run the renewal equation from the seeding infections.
 *
 * Implemented in C++, with a hand-written gradient, in
 * `inst/include/epinow2/renewal_infections.hpp`, which gives the maths.
 *
 * @param seed Vector of seeding infections
 * @param R Vector of reproduction numbers
 * @param gt_rev_pmf Vector of reversed generation time PMF
 * @param pop Initial susceptible population
 * @param use_pop Population adjustment mode (0=none, 1=after nht, 2=all)
 * @param pop_floor Minimum susceptible population
 * @param nht Number of time steps before the adjustment when use_pop = 1
 * @return A vector of infections, starting with the seeding infections
 *
 * @ingroup infections_estimation
 */
vector renewal_infections(vector seed, vector R, vector gt_rev_pmf, real pop,
                          int use_pop, data real pop_floor, int nht);
