// Checks of Moon distance/parallax and EarthField IGRF calculations against reference values
// calculated with astropy (Moon distance) and ppigrf (IGRF-14).

#include <casacore/measures/Measures.h>
#include <casacore/measures/Measures/EarthField.h>
#include <casacore/measures/Measures/MCDirection.h>
#include <casacore/measures/Measures/MDirection.h>
#include <casacore/measures/Measures/MEpoch.h>
#include <casacore/measures/Measures/MPosition.h>
#include <casacore/measures/Measures/MeasConvert.h>
#include <casacore/measures/Measures/MeasFrame.h>
#include <casacore/measures/Measures/MeasTable.h>

#include <boost/test/unit_test.hpp>

#include <cmath>

using namespace casacore;

namespace {
const double kArcsec = M_PI / 180.0 / 3600.0;

MPosition vla() {
  return MPosition(MVPosition(-1601185.4, -5041977.5, 3554875.9), MPosition::ITRF);
}

MEpoch utc(double mjd) { return MEpoch(MVEpoch(mjd), MEpoch::UTC); }

MVDirection convert(const MDirection& in, MDirection::Types type, const MeasFrame& frame) {
  return MDirection::Convert(in, MDirection::Ref(type, frame))().getValue();
}
}  // namespace

BOOST_AUTO_TEST_SUITE(moon_earth_field)

BOOST_AUTO_TEST_CASE(moon_distance) {
  const Vector<double> earth = MeasTable::Planetary(MeasTable::EARTH, 55000.0);
  const Vector<double> moon = MeasTable::Planetary(MeasTable::MOON, 55000.0);
  double sum = 0.0;
  for (size_t i = 0; i != 3; ++i) sum += (moon[i] - earth[i]) * (moon[i] - earth[i]);
  BOOST_CHECK_CLOSE(std::sqrt(sum) * 149597870.7, 380193.0, 0.05);
  // The parallax follows from the distance.
  const MeasFrame frame(utc(55005.1), vla());
  const MDirection direction(MDirection::Ref(MDirection::MOON, frame));
  const MVDirection app = convert(direction, MDirection::APP, frame);
  const MVDirection topo = convert(direction, MDirection::TOPO, frame);
  BOOST_CHECK_CLOSE(app.separation(topo) / kArcsec, 3666.4, 0.05);
}

BOOST_AUTO_TEST_CASE(earth_field) {
  // Minus the field is returned, i.e., it is positive towards the observer.
  EarthField field(EarthField::IGRF, 57023.0);
  const Vector<double> result = field(vla().getValue()).copy();
  const double expected[3] = {-18222.0, -45003.0, 4620.0};
  for (size_t i = 0; i != 3; ++i) BOOST_CHECK_SMALL(result[i] - expected[i], 10.0);
  // Outside its sources a magnetic field has neither curl nor divergence.
  const Vector<double>* derivative = field.derivative(vla().getValue());
  BOOST_CHECK_SMALL(derivative[0][0] + derivative[1][1] + derivative[2][2], 1e-4);
  BOOST_CHECK_SMALL(derivative[0][1] - derivative[1][0], 1e-4);
  BOOST_CHECK_SMALL(derivative[0][2] - derivative[2][0], 1e-4);
  BOOST_CHECK_SMALL(derivative[1][2] - derivative[2][1], 1e-4);
}

BOOST_AUTO_TEST_SUITE_END()
