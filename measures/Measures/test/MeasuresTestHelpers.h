// Shared helpers for the Boost unit tests of the measures module.

#ifndef MEASURES_MEASURESTESTHELPERS_H
#define MEASURES_MEASURESTESTHELPERS_H

#include <casacore/measures/Measures/MDirection.h>
#include <casacore/measures/Measures/MEpoch.h>
#include <casacore/measures/Measures/MPosition.h>
#include <casacore/measures/Measures/MeasConvert.h>
#include <casacore/measures/Measures/MeasFrame.h>

#include <cmath>

namespace casacore::measures_test {

inline constexpr double kArcsecToRadians = M_PI / 180.0 / 3600.0;

// Position of the VLA (ITRF).
inline MPosition Vla() {
  return MPosition(MVPosition(-1601185.4, -5041977.5, 3554875.9), MPosition::ITRF);
}

inline MEpoch Utc(double mjd) { return MEpoch(MVEpoch(mjd), MEpoch::UTC); }

inline MVDirection Convert(const MDirection& in, MDirection::Types type, const MeasFrame& frame) {
  return MDirection::Convert(in, MDirection::Ref(type, frame))().getValue();
}

}  // namespace casacore::measures_test

#endif
