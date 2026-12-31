#include <casacore/scimath/StatsFramework/ClassicalStatistics.h>
#include <casacore/scimath/StatsFramework/FitToHalfStatistics.h>
#include <casacore/scimath/StatsFramework/HingesFencesStatistics.h>

#include <boost/test/unit_test.hpp>

#include <cstddef>
#include <cstdint>
#include <set>
#include <utility>
#include <vector>

using casacore::ClassicalStatistics;
using casacore::FitToHalfStatistics;
using casacore::HingesFencesStatistics;
using casacore::StatisticsData;

BOOST_AUTO_TEST_SUITE(stats_framework)

BOOST_AUTO_TEST_CASE(classical_weighted_multiblock) {
  // Weighted data larger than one block so multiple OpenMP threads advance
  // their weights iterators to their respective starting blocks.
  const std::size_t n = 12000;
  std::vector<double> v(n);
  std::vector<double> w(n);
  double sumWeights = 0;
  double weightedSum = 0;
  for (std::size_t i = 0; i < n; ++i) {
    v[i] = static_cast<double>(i);
    w[i] = i < 4000 ? 1.0 : 3.0;
    sumWeights += w[i];
    weightedSum += w[i] * v[i];
  }
  ClassicalStatistics<double, std::vector<double>::const_iterator,
                      std::vector<bool>::const_iterator, std::vector<double>::const_iterator>
      wcs;
  wcs.setData(v.cbegin(), w.cbegin(), n);
  BOOST_CHECK_CLOSE(wcs.getStatistics().sumweights, sumWeights, 1e-10);
  BOOST_CHECK_CLOSE(wcs.getStatistics().mean, weightedSum / sumWeights, 1e-10);
}

BOOST_AUTO_TEST_CASE(classical_strided_multiblock) {
  // Stride > 1 with more than one block (4000 points).
  const std::size_t n = 12000;
  std::vector<double> v(n);
  for (std::size_t i = 0; i < n; ++i) {
    v[i] = static_cast<double>(i);
  }
  ClassicalStatistics<double, std::vector<double>::const_iterator,
                      std::vector<bool>::const_iterator>
      cs;
  cs.setData(v.cbegin(), n / 2, 2, true);
  BOOST_CHECK_EQUAL(cs.getStatistics().npts, n / 2);
  BOOST_CHECK_CLOSE(cs.getStatistics().mean, static_cast<double>(n / 2 - 1), 1e-10);
  BOOST_REQUIRE(cs.getStatistics().max);
  BOOST_CHECK_EQUAL(*cs.getStatistics().max, static_cast<double>(n - 2));
  BOOST_CHECK_CLOSE(cs.getMedian(), static_cast<double>(n / 2 - 1), 1e-10);
}

BOOST_AUTO_TEST_CASE(classical_call_order_and_assignment) {
  // Results must not depend on call order, assignment, or adding datasets
  // after queries.
  using Stats = ClassicalStatistics<double, std::vector<double>::const_iterator,
                                    std::vector<bool>::const_iterator>;
  const std::vector<double> v0{1, 2, 3, 4, 5};
  const std::vector<double> v1{10, 20, 30, 40, 50, 60};
  Stats cs;
  cs.addData(v0.cbegin(), v0.size());
  BOOST_CHECK_EQUAL(cs.getMedian(), 3.0);
  BOOST_CHECK_EQUAL(cs.getMedianAbsDevMed(), 1.0);
  BOOST_CHECK_EQUAL(cs.getStatistics().npts, 5u);

  Stats assigned;
  assigned = cs;
  BOOST_CHECK_EQUAL(assigned.getStatistics().npts, 5u);
  BOOST_CHECK_EQUAL(assigned.getStatistics().mean, 3.0);

  cs.addData(v1.cbegin(), v1.size());
  BOOST_CHECK_EQUAL(cs.getMedian(), 10.0);
  BOOST_CHECK_EQUAL(cs.getMedianAbsDevMed(), 9.0);
  BOOST_CHECK_EQUAL(cs.getStatistics().npts, 11u);
  BOOST_CHECK_CLOSE(cs.getStatistics().sum, 225.0, 1e-10);
  const std::pair<std::int64_t, std::int64_t> expectedMaxIdx{1, 5};
  BOOST_CHECK(cs.getStatisticIndex(StatisticsData::MAX) == expectedMaxIdx);
}

BOOST_AUTO_TEST_CASE(hinges_fences_add_data_and_all_masked) {
  // The range has to be determined again when adding data.
  using Stats = HingesFencesStatistics<double, std::vector<double>::const_iterator,
                                       std::vector<bool>::const_iterator>;
  const std::vector<double> v0{1, 2, 3, 4, 5};
  const std::vector<double> v1{10, 20, 30, 40, 50, 60};
  Stats hfs{1.0};
  hfs.addData(v0.cbegin(), v0.size());
  BOOST_CHECK_EQUAL(hfs.getStatistics().npts, 5u);
  hfs.addData(v1.cbegin(), v1.size());
  BOOST_CHECK_EQUAL(hfs.getStatistics().npts, 11u);

  // No valid data should give zero points.
  const std::vector<bool> mask(v0.size(), false);
  hfs.setData(v0.cbegin(), mask.cbegin(), v0.size());
  BOOST_CHECK_EQUAL(hfs.getStatistics().npts, 0u);
}

BOOST_AUTO_TEST_CASE(fit_to_half_add_data_resets_real_min_max) {
  // Adding data after getMinMax() or getStatistics() must invalidate cached
  // _realMin/_realMax so subsequent quantile queries match a fresh instance.
  using Stats = FitToHalfStatistics<double, std::vector<double>::const_iterator,
                                    std::vector<bool>::const_iterator>;
  const std::vector<double> v0{1, 2, 3, 4, 5};
  const std::vector<double> v1{-100, 10, 20, 30, 40, 50, 60};
  const std::set<double> fractions{0.25, 0.5, 0.75};

  Stats ref;
  ref.addData(v0.cbegin(), v0.size());
  ref.addData(v1.cbegin(), v1.size());
  const auto expectedQuantiles = ref.getQuantiles(fractions);

  Stats fhs;
  fhs.addData(v0.cbegin(), v0.size());
  double minVal = 0;
  double maxVal = 0;
  fhs.getMinMax(minVal, maxVal);
  fhs.addData(v1.cbegin(), v1.size());
  const auto actualQuantiles = fhs.getQuantiles(fractions);

  for (double q : fractions) {
    BOOST_CHECK_CLOSE(actualQuantiles.at(q), expectedQuantiles.at(q), 1e-10);
  }
}

BOOST_AUTO_TEST_SUITE_END()
