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

#include "MeasuresTestHelpers.h"

#include <cmath>

using casacore::EarthField;
using casacore::MDirection;
using casacore::MeasFrame;
using casacore::MeasTable;
using casacore::MVDirection;
using casacore::Vector;
using casacore::measures_test::Convert;
using casacore::measures_test::kArcsecToRadians;
using casacore::measures_test::Utc;
using casacore::measures_test::Vla;

BOOST_AUTO_TEST_SUITE(moon_earth_field)

BOOST_AUTO_TEST_CASE(moon_distance) {
  const Vector<double> earth = MeasTable::Planetary(MeasTable::EARTH, 55000.0);
  const Vector<double> moon = MeasTable::Planetary(MeasTable::MOON, 55000.0);
  double sum = 0.0;
  for (size_t i = 0; i != 3; ++i) sum += (moon[i] - earth[i]) * (moon[i] - earth[i]);
  BOOST_CHECK_CLOSE(std::sqrt(sum) * 149597870.7, 380193.0, 0.05);
  // The parallax follows from the distance.
  const MeasFrame frame(Utc(55005.1), Vla());
  const MDirection direction{MDirection::Ref(MDirection::MOON, frame)};
  const MVDirection app = Convert(direction, MDirection::APP, frame);
  const MVDirection topo = Convert(direction, MDirection::TOPO, frame);
  BOOST_CHECK_CLOSE(app.separation(topo) / kArcsecToRadians, 3666.4, 0.05);
}

BOOST_AUTO_TEST_CASE(earth_field) {
  // Minus the field is returned, i.e., it is positive towards the observer.
  EarthField field(EarthField::IGRF, 57023.0);
  const Vector<double> result = field(Vla().getValue()).copy();
  const double expected[3] = {-18222.0, -45003.0, 4620.0};
  for (size_t i = 0; i != 3; ++i) BOOST_CHECK_SMALL(result[i] - expected[i], 10.0);
  // Outside its sources a magnetic field has neither curl nor divergence.
  const Vector<double>* derivative = field.derivative(Vla().getValue());
  BOOST_CHECK_SMALL(derivative[0][0] + derivative[1][1] + derivative[2][2], 1e-4);
  BOOST_CHECK_SMALL(derivative[0][1] - derivative[1][0], 1e-4);
  BOOST_CHECK_SMALL(derivative[0][2] - derivative[2][0], 1e-4);
  BOOST_CHECK_SMALL(derivative[1][2] - derivative[2][1], 1e-4);
}

BOOST_AUTO_TEST_SUITE_END()
