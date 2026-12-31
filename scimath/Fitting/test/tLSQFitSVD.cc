#include <casacore/scimath/Fitting/LSQFit.h>

#include <boost/test/unit_test.hpp>

#include <array>

BOOST_AUTO_TEST_CASE(lsqfit_rank_deficient_svd) {
  casacore::LSQFit fit(2);
  const std::array<double, 2> row = {1.0, 1.0};
  for (unsigned int i = 0; i < 4; ++i) fit.makeNorm(row.data(), 1.0, 2.0);

  unsigned int rank = 0;
  BOOST_REQUIRE(fit.invert(rank, true));
  BOOST_CHECK_EQUAL(rank, 1u);

  std::array<double, 2> before;
  fit.solve(before.data());
  BOOST_CHECK_CLOSE(before[0], 1.0, 1e-10);
  BOOST_CHECK_CLOSE(before[1], 1.0, 1e-10);

  std::array<double, 4> covariance;
  BOOST_REQUIRE(fit.getCovariance(covariance.data()));
  for (double value : covariance) BOOST_CHECK_CLOSE(value, 0.0625, 1e-10);

  std::array<double, 2> after;
  fit.solve(after.data());
  BOOST_CHECK_CLOSE(after[0], 1.0, 1e-10);
  BOOST_CHECK_CLOSE(after[1], 1.0, 1e-10);
  BOOST_CHECK_SMALL(fit.getSD(), 1e-4);
}

BOOST_AUTO_TEST_CASE(lsqfit_rank_deficient_svd_with_pivot) {
  casacore::LSQFit fit(3);
  const std::array<double, 3> first = {1.0, 1.0, 0.0};
  const std::array<double, 3> second = {0.0, 0.0, 1.0};
  fit.makeNorm(first.data(), 1.0, 2.0);
  fit.makeNorm(second.data(), 1.0, 3.0);

  unsigned int rank = 0;
  BOOST_REQUIRE(fit.invert(rank, true));
  BOOST_CHECK_EQUAL(rank, 2u);

  std::array<double, 3> before;
  fit.solve(before.data());
  BOOST_CHECK_CLOSE(before[0], 1.0, 1e-10);
  BOOST_CHECK_CLOSE(before[1], 1.0, 1e-10);
  BOOST_CHECK_CLOSE(before[2], 3.0, 1e-10);

  std::array<double, 9> covariance;
  BOOST_REQUIRE(fit.getCovariance(covariance.data()));
  BOOST_CHECK_CLOSE(covariance[0], 0.25, 1e-10);
  BOOST_CHECK_CLOSE(covariance[1], 0.25, 1e-10);
  BOOST_CHECK_SMALL(covariance[2], 1e-12);
  BOOST_CHECK_CLOSE(covariance[3], 0.25, 1e-10);
  BOOST_CHECK_CLOSE(covariance[4], 0.25, 1e-10);
  BOOST_CHECK_SMALL(covariance[5], 1e-12);
  BOOST_CHECK_SMALL(covariance[6], 1e-12);
  BOOST_CHECK_SMALL(covariance[7], 1e-12);
  BOOST_CHECK_CLOSE(covariance[8], 1.0, 1e-10);

  std::array<double, 3> after;
  fit.solve(after.data());
  BOOST_CHECK_CLOSE(after[0], 1.0, 1e-10);
  BOOST_CHECK_CLOSE(after[1], 1.0, 1e-10);
  BOOST_CHECK_CLOSE(after[2], 3.0, 1e-10);
}
