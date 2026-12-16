#include <casacore/scimath/Fitting/LSQFit.h>

#include <boost/test/unit_test.hpp>

#include <array>
#include <cmath>

BOOST_AUTO_TEST_CASE(lsqfit_straight_line) {
  casacore::LSQFit fit(2);
  const std::array<double, 4> observations = {3.0, 4.0, 7.0, 12.0};
  for (std::size_t x = 0; x < observations.size(); ++x) {
    const std::array<double, 2> row = {1.0, static_cast<double>(x)};
    fit.makeNorm(row.data(), 1.0, observations[x]);
  }

  unsigned int rank = 0;
  BOOST_REQUIRE(fit.invert(rank));
  BOOST_CHECK_EQUAL(rank, 2u);

  std::array<double, 2> solution;
  fit.solve(solution.data());
  BOOST_CHECK_CLOSE(solution[0], 2.0, 1e-10);
  BOOST_CHECK_CLOSE(solution[1], 3.0, 1e-10);
  BOOST_CHECK_CLOSE(fit.getChi2(), 4.0, 1e-10);
  BOOST_CHECK_CLOSE(fit.getSD(), std::sqrt(2.0), 1e-10);
}
