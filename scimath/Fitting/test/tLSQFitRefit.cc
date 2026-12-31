#include <casacore/scimath/Fitting/LSQFit.h>

#include <boost/test/unit_test.hpp>

#include <array>
#include <complex>

BOOST_AUTO_TEST_SUITE(lsqfit_refit)

void CheckRank(casacore::LSQFit &fit, unsigned int expected, bool svd = false) {
  unsigned int rank = 0;
  BOOST_REQUIRE(fit.invert(rank, svd));
  BOOST_CHECK_EQUAL(rank, expected);
}

void CheckEquationAfterCovariance(unsigned int constraints, double x, double y) {
  casacore::LSQFit fit(3, constraints);
  const std::array<double, 3> constraint = {1, -1, 0};
  if (constraints) BOOST_REQUIRE(fit.setConstraint(0, constraint.data(), 0.0));
  for (unsigned int i = 0; i < 3; ++i) {
    std::array<double, 3> row = {};
    row[i] = 1.0;
    fit.makeNorm(row.data(), 1.0, i + 1.0);
  }
  CheckRank(fit, 3 + constraints);
  std::array<double, 9> covariance;
  BOOST_REQUIRE(fit.getCovariance(covariance.data()));

  const std::array<double, 3> sum = {1, 1, 1};
  fit.makeNorm(sum.data(), 1.0, 20.0);
  CheckRank(fit, 3 + constraints);
  std::array<double, 3> solution;
  fit.solve(solution.data());
  BOOST_CHECK_CLOSE(solution[0], x, 1e-10);
  BOOST_CHECK_CLOSE(solution[1], y, 1e-10);
  BOOST_CHECK_CLOSE(solution[2], 6.5, 1e-10);
  CheckRank(fit, 3 + constraints);
}

struct Workspaces : casacore::LSQFit {
  using LSQFit::lar_p;
  using LSQFit::LSQFit;
  using LSQFit::wcov_p;
  using LSQFit::wsol_p;
};

BOOST_AUTO_TEST_CASE(equation_after_covariance) { CheckEquationAfterCovariance(0, 4.5, 5.5); }

BOOST_AUTO_TEST_CASE(constrained_equation_after_covariance) {
  CheckEquationAfterCovariance(1, 5.0, 5.0);
}

BOOST_AUTO_TEST_CASE(second_constraint_after_solve) {
  Workspaces fit(2, 1);
  const std::array<double, 2> difference = {1, -1};
  const std::array<double, 2> x = {1, 0};
  const std::array<double, 2> y = {0, 1};
  BOOST_REQUIRE(fit.setConstraint(0, difference.data(), 0.0));
  fit.makeNorm(x.data(), 1.0, 1.0);
  fit.makeNorm(y.data(), 1.0, 3.0);
  CheckRank(fit, 3);
  std::array<double, 2> solution;
  fit.solve(solution.data());
  BOOST_CHECK_CLOSE(solution[0], 2.0, 1e-10);
  BOOST_CHECK_CLOSE(solution[1], 2.0, 1e-10);
  BOOST_REQUIRE(fit.lar_p != nullptr);
  BOOST_REQUIRE(fit.wsol_p != nullptr);

  const std::array<double, 2> sum = {1, 1};
  BOOST_REQUIRE(fit.addConstraint(sum.data(), 4.0));
  BOOST_REQUIRE(fit.lar_p == nullptr);
  BOOST_REQUIRE(fit.wsol_p == nullptr);
  CheckRank(fit, 4);
  fit.solve(solution.data());
  BOOST_CHECK_CLOSE(solution[0], 2.0, 1e-10);
  BOOST_CHECK_CLOSE(solution[1], 2.0, 1e-10);
  CheckRank(fit, 4);
}

BOOST_AUTO_TEST_CASE(constraint_after_complex_covariance) {
  Workspaces fit(1, casacore::LSQComplex());
  const std::complex<double> one(1.0);
  fit.makeNorm(&one, 1.0, one);
  CheckRank(fit, 2);
  std::complex<double> covariance;
  BOOST_REQUIRE(fit.getCovariance(&covariance));
  BOOST_REQUIRE(fit.wcov_p != nullptr);
  BOOST_REQUIRE(fit.addConstraint(&one, one));
  BOOST_CHECK(fit.wcov_p == nullptr);
}

BOOST_AUTO_TEST_CASE(equation_restores_full_rank) {
  casacore::LSQFit fit(3);
  const std::array<double, 3> sum = {1, 1, 0};
  const std::array<double, 3> z = {0, 0, 1};
  const std::array<double, 3> difference = {1, -1, 0};
  fit.makeNorm(sum.data(), 1.0, 2.0);
  fit.makeNorm(z.data(), 1.0, 3.0);
  CheckRank(fit, 2, true);

  fit.makeNorm(difference.data(), 1.0, 0.0);
  CheckRank(fit, 3, true);
  std::array<double, 3> solution;
  fit.solve(solution.data());
  BOOST_CHECK_CLOSE(solution[0], 1.0, 1e-10);
  BOOST_CHECK_CLOSE(solution[1], 1.0, 1e-10);
  BOOST_CHECK_CLOSE(solution[2], 3.0, 1e-10);
  CheckRank(fit, 3, true);
}

BOOST_AUTO_TEST_SUITE_END()
