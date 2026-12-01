// Definition of renewal_infections() for the stanli backend, which cannot use the C++
// implementation the other backends get from the package header. stanli
// finds this file before functions/cpp/renewal_infections.stan, which only declares
// the function, because inst/stan/stanli comes first on its include path.
#include reference/renewal.stan

vector renewal_infections(vector seed, vector R, vector gt_rev_pmf, real pop,
                          int use_pop, data real pop_floor, int nht) {
  return renewal_infections_stan(
    seed, R, gt_rev_pmf, pop, use_pop, pop_floor, nht
  );
}
