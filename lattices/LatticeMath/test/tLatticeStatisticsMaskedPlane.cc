#include <casacore/casa/Arrays/Array.h>
#include <casacore/casa/Arrays/ArrayMath.h>
#include <casacore/casa/Arrays/IPosition.h>
#include <casacore/casa/Arrays/Vector.h>
#include <casacore/casa/Logging/LogIO.h>
#include <casacore/casa/Logging/LogOrigin.h>
#include <casacore/lattices/Lattices/ArrayLattice.h>
#include <casacore/lattices/Lattices/SubLattice.h>
#include <casacore/lattices/LatticeMath/LatticeStatistics.h>

#include <boost/test/unit_test.hpp>

using casacore::Array;
using casacore::ArrayLattice;
using casacore::IPosition;
using casacore::LatticeStatistics;
using casacore::LatticeStatsBase;
using casacore::LogIO;
using casacore::LogOrigin;
using casacore::SubLattice;
using casacore::Vector;

BOOST_AUTO_TEST_SUITE(lattice_statistics)

// Check that a completely masked plane does not fail statistics for the
// remaining planes.
BOOST_AUTO_TEST_CASE(masked_plane) {
  LogOrigin lor{"tLatticeStatisticsMaskedPlane", "masked_plane", WHERE};
  LogIO os{lor};
  const IPosition shape{6, 5, 3};
  Array<float> data(shape);
  casacore::indgen(data);
  Array<bool> mask(shape);
  mask = true;
  mask(IPosition{0, 0, 1}, IPosition{5, 4, 1}) = false;
  ArrayLattice<float> lattice(data);
  ArrayLattice<bool> maskLattice(mask);
  SubLattice<float> subLattice(lattice, true);
  subLattice.setPixelMask(maskLattice, false);
  const Vector<int> axes{0, 1};
  for (int algorithm = 0; algorithm < 5; ++algorithm) {
    LatticeStatistics<float> stats(subLattice, os, false, true);
    BOOST_REQUIRE(stats.setAxes(axes));
    switch (algorithm) {
      case 1:
        stats.configureHingesFences(1.5);
        break;
      case 2:
        stats.configureChauvenet(3.0, 2);
        break;
      case 3:
        stats.configureFitToHalf();
        break;
      case 4:
        stats.configureBiweight(3, 6.0);
        break;
      default:
        break;
    }
    Array<double> npts;
    Array<double> mean;
    BOOST_REQUIRE(stats.getStatistic(npts, LatticeStatsBase::NPTS));
    BOOST_REQUIRE(stats.getStatistic(mean, LatticeStatsBase::MEAN));
    BOOST_CHECK_EQUAL(npts(IPosition{0}), 30.0);
    BOOST_CHECK_EQUAL(npts(IPosition{1}), 0.0);
    BOOST_CHECK_EQUAL(npts(IPosition{2}), 30.0);
    BOOST_CHECK_CLOSE(mean(IPosition{0}), 14.5, 1e-4);
    BOOST_CHECK_CLOSE(mean(IPosition{2}), 74.5, 1e-4);
  }
}

BOOST_AUTO_TEST_SUITE_END()
