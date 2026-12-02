// stanli cannot use the C++ header, so it finds this definition before
// the declaration in functions/cpp/renewal_infections.stan.
#include reference/renewal.stan

vector renewal_infections(vector seed, vector R, vector gt_rev_pmf, real pop,
                          int use_pop, data real pop_floor, int nht) {
  return renewal_infections_stan(
    seed, R, gt_rev_pmf, pop, use_pop, pop_floor, nht
  );
}
