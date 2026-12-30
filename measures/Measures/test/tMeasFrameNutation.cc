// Regression tests for MeasFrame direction cache invalidation and B1950 nutation interpolation.

#include <casacore/measures/Measures.h>
#include <casacore/measures/Measures/MCDirection.h>
#include <casacore/measures/Measures/MCFrequency.h>
#include <casacore/measures/Measures/MDirection.h>
#include <casacore/measures/Measures/MEpoch.h>
#include <casacore/measures/Measures/MFrequency.h>
#include <casacore/measures/Measures/MPosition.h>
#include <casacore/measures/Measures/MeasConvert.h>
#include <casacore/measures/Measures/MeasFrame.h>
#include <casacore/measures/Measures/Nutation.h>

#include <boost/test/unit_test.hpp>

#include "MeasuresTestHelpers.h"

#include <cmath>

using casacore::Euler;
using casacore::MDirection;
using casacore::MeasFrame;
using casacore::MEpoch;
using casacore::MFrequency;
using casacore::MPosition;
using casacore::MVDirection;
using casacore::MVEpoch;
using casacore::MVFrequency;
using casacore::MVPosition;
using casacore::Nutation;
using casacore::measures_test::Convert;
using casacore::measures_test::kArcsecToRadians;
using casacore::measures_test::Utc;
using casacore::measures_test::Vla;

BOOST_AUTO_TEST_SUITE(measframe_nutation)

BOOST_AUTO_TEST_CASE(frame_direction_after_reset) {
  const MDirection azel(MVDirection(1.7, 0.9), MDirection::Ref(MDirection::AZEL));
  for (const MDirection& direction : {azel, MDirection(MDirection::Ref(MDirection::SUN))}) {
    MeasFrame frame(Utc(59000.0), Vla());
    frame.set(direction);
    MVDirection j2000;
    frame.getJ2000(j2000);
    MeasFrame expected_frame(Utc(59000.3), Vla());
    expected_frame.set(direction);
    MVDirection expected;
    expected_frame.getJ2000(expected);
    frame.resetEpoch(MVEpoch(59000.3));
    frame.getJ2000(j2000);
    BOOST_CHECK_SMALL(j2000.separation(expected), 1e-9);
  }
  // Also verify TOPO->BARY frequency conversion after resetEpoch.
  {
    const MDirection sun{MDirection::Ref(MDirection::SUN)};
    MeasFrame frame(Utc(59000.0), Vla());
    frame.set(sun);
    MFrequency::Convert conv(MFrequency::TOPO, MFrequency::Ref(MFrequency::BARY, frame));
    conv(MVFrequency(1e9));
    frame.resetEpoch(MVEpoch(59030.2));
    const double reused = conv(MVFrequency(1e9)).getValue().getValue();
    MeasFrame fresh_frame(Utc(59030.2), Vla());
    fresh_frame.set(sun);
    const double fresh =
        MFrequency::Convert(MFrequency::TOPO,
                            MFrequency::Ref(MFrequency::BARY, fresh_frame))(MVFrequency(1e9))
            .getValue()
            .getValue();
    BOOST_CHECK_CLOSE(reused, fresh, 1e-10);
  }
  // The position matters as well for AZEL.
  const MPosition wsrt(MVPosition(3828763.1, 442449.1, 5064923.0), MPosition::ITRF);
  MeasFrame frame(Utc(59000.0), Vla());
  frame.set(azel);
  MVDirection j2000;
  frame.getJ2000(j2000);
  frame.resetPosition(wsrt.getValue());
  frame.getJ2000(j2000);
  MeasFrame expected_frame(Utc(59000.0), wsrt);
  expected_frame.set(azel);
  MVDirection expected;
  expected_frame.getJ2000(expected);
  BOOST_CHECK_SMALL(j2000.separation(expected), 1e-9);
}

BOOST_AUTO_TEST_CASE(b1950_nutation_interpolation) {
  const MDirection direction(MVDirection(0.7, 1.0), MDirection::B1950);
  MeasFrame frame(Utc(59000.0));
  MDirection::Convert converter(direction, MDirection::Ref(MDirection::APP, frame));
  converter();
  // This is within the interval in which derivatives are used.
  frame.resetEpoch(MVEpoch(59000.039));
  const MVDirection expected = Convert(direction, MDirection::APP, MeasFrame(Utc(59000.039)));
  BOOST_CHECK_SMALL(converter().getValue().separation(expected), 1e-3 * kArcsecToRadians);

  // Check analytic derivatives against central finite differences for B1950 and STANDARD.
  const double epoch = 59000.0;
  const double step = 0.05;
  for (Nutation::NutationTypes type : {Nutation::B1950, Nutation::STANDARD}) {
    Nutation nut_deriv(type);
    const Euler deriv = nut_deriv.derivative(epoch);
    Nutation nut_plus(type);
    Nutation nut_minus(type);
    const Euler plus = nut_plus(epoch + step);
    const Euler minus = nut_minus(epoch - step);
    for (unsigned int i = 0; i != 3; ++i) {
      const double fd = (plus(i) - minus(i)) / (2.0 * step);
      BOOST_CHECK_SMALL(deriv(i) - fd, 1e-9);
    }
  }
}

BOOST_AUTO_TEST_SUITE_END()
