// Regression tests for MeasFrame direction cache invalidation.

#include <casacore/measures/Measures.h>
#include <casacore/measures/Measures/MCDirection.h>
#include <casacore/measures/Measures/MCFrequency.h>
#include <casacore/measures/Measures/MDirection.h>
#include <casacore/measures/Measures/MEpoch.h>
#include <casacore/measures/Measures/MFrequency.h>
#include <casacore/measures/Measures/MPosition.h>
#include <casacore/measures/Measures/MeasConvert.h>
#include <casacore/measures/Measures/MeasFrame.h>

#include <boost/test/unit_test.hpp>

using namespace casacore;

namespace {
MPosition vla() {
  return MPosition(MVPosition(-1601185.4, -5041977.5, 3554875.9), MPosition::ITRF);
}

MEpoch utc(double mjd) { return MEpoch(MVEpoch(mjd), MEpoch::UTC); }
}  // namespace

BOOST_AUTO_TEST_SUITE(measframe_nutation)

BOOST_AUTO_TEST_CASE(frame_direction_after_reset) {
  const MDirection azel(MVDirection(1.7, 0.9), MDirection::Ref(MDirection::AZEL));
  for (const MDirection& direction : {azel, MDirection(MDirection::Ref(MDirection::SUN))}) {
    MeasFrame frame(utc(59000.0), vla());
    frame.set(direction);
    MVDirection j2000;
    frame.getJ2000(j2000);
    MeasFrame expected_frame(utc(59000.3), vla());
    expected_frame.set(direction);
    MVDirection expected;
    expected_frame.getJ2000(expected);
    frame.resetEpoch(MVEpoch(59000.3));
    frame.getJ2000(j2000);
    BOOST_CHECK_SMALL(j2000.separation(expected), 1e-9);
  }
  // Also verify TOPO->BARY frequency conversion after resetEpoch.
  {
    const MDirection sun(MDirection::Ref(MDirection::SUN));
    MeasFrame frame(utc(59000.0), vla());
    frame.set(sun);
    MFrequency::Convert conv(MFrequency::TOPO, MFrequency::Ref(MFrequency::BARY, frame));
    conv(MVFrequency(1e9));
    frame.resetEpoch(MVEpoch(59030.2));
    const double reused = conv(MVFrequency(1e9)).getValue().getValue();
    MeasFrame fresh_frame(utc(59030.2), vla());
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
  MeasFrame frame(utc(59000.0), vla());
  frame.set(azel);
  MVDirection j2000;
  frame.getJ2000(j2000);
  frame.resetPosition(wsrt.getValue());
  frame.getJ2000(j2000);
  MeasFrame expected_frame(utc(59000.0), wsrt);
  expected_frame.set(azel);
  MVDirection expected;
  expected_frame.getJ2000(expected);
  BOOST_CHECK_SMALL(j2000.separation(expected), 1e-9);
}

BOOST_AUTO_TEST_SUITE_END()
