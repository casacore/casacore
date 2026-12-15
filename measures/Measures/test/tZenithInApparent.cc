#include <casacore/casa/Quanta/Euler.h>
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

BOOST_AUTO_TEST_CASE(zenith_in_apparent) {
  const MPosition vla(MVPosition(-1601087.19, -5041339.84, 3555815.86), MPosition::ITRF);
  for (double hours : {10.36, 16.0, 25.5}) {
    MeasFrame frame(MEpoch(Quantity(56529 + hours / 24, "d"), MEpoch::UTC), vla);
    double last, lng, lat, tdb, radius;
    frame.getLASTr(last);
    frame.getLong(lng);
    frame.getLat(lat);
    frame.getTDB(tdb);
    frame.getRadius(radius);
    const Euler pm = MeasTable::polarMotion(tdb);
    const double x = -pm(0);
    const double y = -pm(1);
    const MDirection zenith(MVDirection(0, lat), MDirection::Ref(MDirection::HADEC, frame));
    const MVDirection app = MDirection::Convert(zenith, MDirection::APP)().getValue();
    const double dRA = std::remainder(app.getLong() - last, 2.0 * M_PI);
    const double dDec = app.getLat() - lat;
    const double expectedDec = x * std::cos(lng) - y * std::sin(lng);
    const double polarRA = (x * std::sin(lng) + y * std::cos(lng)) * std::tan(lat);
    const double diurnal = MeasTable::diurnalAber(radius, tdb);
    BOOST_TEST_CONTEXT("hours = " << hours << ", x = " << x << ", y = " << y) {
      BOOST_CHECK_LT(std::abs(dDec - expectedDec), 1e-10);
      BOOST_CHECK_LT(std::abs(dRA - polarRA + diurnal), 1e-10);
    }
  }
}
