// # SolarPos.cc: Solar position class
// # Copyright (C) 1995,1996,1997,1998,1999,2002
// # Associated Universities, Inc. Washington DC, USA.
// #
// # This library is free software; you can redistribute it and/or modify it
// # under the terms of the GNU Library General Public License as published by
// # the Free Software Foundation; either version 2 of the License, or (at your
// # option) any later version.
// #
// # This library is distributed in the hope that it will be useful, but WITHOUT
// # ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or
// # FITNESS FOR A PARTICULAR PURPOSE.  See the GNU Library General Public
// # License for more details.
// #
// # You should have received a copy of the GNU Library General Public License
// # along with this library; if not, write to the Free Software Foundation,
// # Inc., 675 Massachusetts Ave, Cambridge, MA 02139, USA.
// #
// # Correspondence concerning AIPS++ should be addressed as follows:
// #        Internet email: casa-feedback@nrao.edu.
// #        Postal address: AIPS++ Project Office
// #                        National Radio Astronomy Observatory
// #                        520 Edgemont Road
// #                        Charlottesville, VA 22903-2475 USA

// # Includes
#include <casacore/measures/Measures/SolarPos.h>
#include <casacore/casa/BasicSL/Constants.h>
#include <casacore/casa/Arrays/ArrayMath.h>
#include <casacore/measures/Measures/MeasTable.h>
#include <casacore/casa/System/AipsrcValue.h>

#include <string>

namespace casacore {  // # NAMESPACE CASACORE - BEGIN

// # Constructors
SolarPos::SolarPos() : method(SolarPos::STANDARD), lres(0) {
  std::call_once(initialize_once_flag, initialize_statics);
}

SolarPos::SolarPos(const SolarPos &other) { copy(other); }

SolarPos::SolarPos(SolarPosTypes type) : method(type), lres(0) {
  std::call_once(initialize_once_flag, initialize_statics);
}

SolarPos &SolarPos::operator=(const SolarPos &other) {
  if (this != &other) {
    copy(other);
  }
  return *this;
}

void SolarPos::copy(const SolarPos &other) {
  method = other.method;
  checkEpoch = other.checkEpoch;
  checkSunEpoch = other.checkSunEpoch;
  for (int i = 0; i < 3; i++) {
    sval[i] = other.sval[i];
    eval[i] = other.eval[i];
    dsval[i] = other.dsval[i];
    deval[i] = other.deval[i];
  }
  for (int j = 0; j < 6; j++) {
    result[j] = other.result[j];
  }
}

// # Destructor
SolarPos::~SolarPos() {}

// # Operators
//  Calculate Solar Position
const MVPosition &SolarPos::operator()(double epoch) {
  calcEarth(epoch);
  double dt = epoch - checkEpoch;
  lres++;
  lres %= 6;
  for (int i = 0; i < 3; i++) {
    result[lres](i) = (-eval[i] - dt * deval[i]);
  }
  // Convert to rectangular
  if (!AipsrcValue<bool>::get(SolarPos::usejpl_reg)) {
    result[lres] = MeasTable::posToRect() * result[lres];
  }
  return result[lres];
}

// # Member functions
const MVPosition &SolarPos::baryEarth(double epoch) {
  calcEarth(epoch);
  calcSun(epoch);
  int i;
  double dt = epoch - checkEpoch;
  lres++;
  lres %= 6;
  for (i = 0; i < 3; i++) {
    result[lres](i) = eval[i] + dt * deval[i];
  }
  dt = epoch - checkSunEpoch;
  for (i = 0; i < 3; i++) {
    result[lres](i) -= (sval[i] + dt * dsval[i]);
  }
  // Convert to rectangular
  if (!AipsrcValue<bool>::get(SolarPos::usejpl_reg)) {
    result[lres] = MeasTable::posToRect() * result[lres];
  }
  return result[lres];
}

const MVPosition &SolarPos::barySun(double epoch) {
  calcSun(epoch);
  double dt = epoch - checkSunEpoch;
  lres++;
  lres %= 6;
  for (int i = 0; i < 3; i++) {
    result[lres](i) = (-sval[i] - dt * dsval[i]);
  }
  // Convert to rectangular
  if (!AipsrcValue<bool>::get(SolarPos::usejpl_reg)) {
    result[lres] = MeasTable::posToRect() * result[lres];
  }
  return result[lres];
}

const MVPosition &SolarPos::derivative(double epoch) {
  calcEarth(epoch);
  lres++;
  lres %= 6;
  for (int i = 0; i < 3; i++) {
    result[lres](i) = (-deval[i]);
  }
  // Convert to rectangular
  if (!AipsrcValue<bool>::get(SolarPos::usejpl_reg)) {
    result[lres] = MeasTable::posToRect() * result[lres];
  }
  return result[lres];
}

const MVPosition &SolarPos::baryEarthDerivative(double epoch) {
  calcEarth(epoch);
  calcSun(epoch);
  lres++;
  lres %= 6;
  for (int i = 0; i < 3; i++) {
    result[lres](i) = (deval[i] - dsval[i]);
  }
  // Convert to rectangular
  if (!AipsrcValue<bool>::get(SolarPos::usejpl_reg)) {
    result[lres] = MeasTable::posToRect() * result[lres];
  }
  return result[lres];
}

const MVPosition &SolarPos::barySunDerivative(double epoch) {
  calcSun(epoch);
  lres++;
  lres %= 6;
  for (int i = 0; i < 3; i++) {
    result[lres](i) = (-dsval[i]);
  }
  // Convert to rectangular
  if (!AipsrcValue<bool>::get(SolarPos::usejpl_reg)) {
    result[lres] = MeasTable::posToRect() * result[lres];
  }
  return result[lres];
}

void SolarPos::initialize_statics() {
  // Get the interpolation interval
  interval_reg = AipsrcValue<double>::registerRC(std::string("measures.solarpos.d_interval"),
                                                 Unit("d"), Unit("d"), SolarPos::INTV);
  usejpl_reg = AipsrcValue<bool>::registerRC(std::string("measures.solarpos.b_usejpl"), false);
}

void SolarPos::refresh() {
  checkEpoch = 1e30;
  checkSunEpoch = 1e30;
}

void SolarPos::calcEarth(double t) {
  if (!nearAbs(t, checkEpoch, AipsrcValue<double>::get(SolarPos::interval_reg))) {
    checkEpoch = t;
    switch (method) {
      default:
        t = (t - MeasData::MJD2000) / MeasData::JDCEN;
        break;
    }
    int i, j;
    Vector<double> fa(12), dfa(12);
    for (i = 0; i < 3; i++) {
      eval[i] = deval[i] = double(0);
    }
    double dtmp, ddtmp;
    switch (method) {
      default:
        if (AipsrcValue<bool>::get(SolarPos::usejpl_reg)) {
          Vector<double> mypl = MeasTable::Planetary(MeasTable::EARTH, checkEpoch);
          for (i = 0; i < 3; i++) {
            eval[i] = mypl(i);
            deval[i] = mypl(i + 3);
          }
          Vector<double> mypl1 = MeasTable::Planetary(MeasTable::SUN, checkEpoch);
          for (i = 0; i < 3; i++) {
            eval[i] -= mypl1(i);
            deval[i] -= mypl1(i + 3);
          }
        } else {
          for (i = 0; i < 12; i++) {
            fa(i) = MeasTable::posArg(i)(t);
            dfa(i) = MeasTable::posArgDeriv(i)(t);
          }
          std::shared_ptr<Matrix<double>> mul = MeasTable::mulPosEarthXY(t, 1e-6);
          DebugAssert(mul->contiguousStorage(), AipsError);
          const double *mulPosEarthXY = mul->data();
          for (i = 0; i < 189; i++) {
            dtmp = ddtmp = 0;
            for (j = 0; j < 12; j++) {
              dtmp += MeasTable::mulPosEarthXYArg(i)[j] * fa[j];
              ddtmp += MeasTable::mulPosEarthXYArg(i)[j] * dfa[j];
            }
            const double sinpos0 = sin(dtmp + mulPosEarthXY[0]);
            const double cospos0 = cos(dtmp + mulPosEarthXY[0]);
            const double sinpos2 = sin(dtmp + mulPosEarthXY[2]);
            const double cospos2 = cos(dtmp + mulPosEarthXY[2]);
            eval[0] += mulPosEarthXY[1] * sinpos0;
            eval[1] += mulPosEarthXY[3] * sinpos2;
            deval[0] += mulPosEarthXY[5] * sinpos0 + mulPosEarthXY[1] * cospos0 * ddtmp;
            deval[1] += mulPosEarthXY[7] * sinpos2 + mulPosEarthXY[3] * cospos2 * ddtmp;
            mulPosEarthXY += 8;
          }
          mul = MeasTable::mulPosEarthZ(t, 1e-6);
          DebugAssert(mul->contiguousStorage(), AipsError);
          const double *mulPosEarthZ = mul->data();
          for (i = 0; i < 32; i++) {
            dtmp = ddtmp = 0;
            for (j = 0; j < 12; j++) {
              dtmp += MeasTable::mulPosEarthZArg(i)[j] * fa[j];
              ddtmp += MeasTable::mulPosEarthZArg(i)[j] * dfa[j];
            }
            const double sinpos0 = sin(dtmp + mulPosEarthZ[0]);
            const double cospos0 = cos(dtmp + mulPosEarthZ[0]);
            eval[2] += mulPosEarthZ[1] * sinpos0;
            deval[2] += mulPosEarthZ[3] * sinpos0 + mulPosEarthZ[1] * cospos0 * ddtmp;
            mulPosEarthZ += 4;
          }
          for (i = 0; i < 3; i++) {
            deval[i] /= MeasData::JDCEN;
          }
        }
        break;
    }
  }
}

void SolarPos::calcSun(double t) {
  if (!nearAbs(t, checkSunEpoch, AipsrcValue<double>::get(SolarPos::interval_reg))) {
    checkSunEpoch = t;
    switch (method) {
      default:
        t = (t - MeasData::MJD2000) / MeasData::JDCEN;
        break;
    }
    int i, j;
    Vector<double> fa(12), dfa(12);
    for (i = 0; i < 3; i++) {
      sval[i] = dsval[i] = double(0);
    }
    double dtmp, ddtmp;
    switch (method) {
      default:
        if (AipsrcValue<bool>::get(SolarPos::usejpl_reg)) {
          Vector<double> mypl = MeasTable::Planetary(MeasTable::SUN, checkEpoch);
          for (i = 0; i < 3; i++) {
            sval[i] = -mypl(i);
            dsval[i] = -mypl(i + 3);
          }
        } else {
          for (i = 0; i < 12; i++) {
            fa(i) = MeasTable::posArg(i)(t);
            dfa(i) = MeasTable::posArgDeriv(i)(t);
          }
          std::shared_ptr<Matrix<double>> mul = MeasTable::mulPosSunXY(t, 1e-6);
          DebugAssert(mul->contiguousStorage(), AipsError);
          const double *mulPosSunXY = mul->data();
          for (i = 0; i < 98; i++) {
            dtmp = ddtmp = 0;
            for (j = 0; j < 12; j++) {
              dtmp += MeasTable::mulPosSunXYArg(i)[j] * fa[j];
              ddtmp += MeasTable::mulPosSunXYArg(i)[j] * dfa[j];
            }
            sval[0] += mulPosSunXY[1] * sin(dtmp + mulPosSunXY[0]);
            sval[1] += mulPosSunXY[3] * sin(dtmp + mulPosSunXY[2]);
            dsval[0] += mulPosSunXY[5] * sin(dtmp + mulPosSunXY[0]) +
                        mulPosSunXY[1] * cos(dtmp + mulPosSunXY[0]) * ddtmp;
            dsval[1] += mulPosSunXY[7] * sin(dtmp + mulPosSunXY[2]) +
                        mulPosSunXY[3] * cos(dtmp + mulPosSunXY[2]) * ddtmp;
            mulPosSunXY += 8;
          }
          mul = MeasTable::mulPosSunZ(t, 1e-6);
          DebugAssert(mul->contiguousStorage(), AipsError);
          const double *mulPosSunZ = mul->data();
          for (i = 0; i < 29; i++) {
            dtmp = ddtmp = 0;
            for (j = 0; j < 12; j++) {
              dtmp += MeasTable::mulPosSunZArg(i)[j] * fa[j];
              ddtmp += MeasTable::mulPosSunZArg(i)[j] * dfa[j];
            }
            sval[2] += mulPosSunZ[1] * sin(dtmp + mulPosSunZ[0]);
            dsval[2] += mulPosSunZ[3] * sin(dtmp + mulPosSunZ[0]) +
                        mulPosSunZ[1] * cos(dtmp + mulPosSunZ[0]) * ddtmp;
            mulPosSunZ += 4;
          }
          for (i = 0; i < 3; i++) {
            dsval[i] /= MeasData::JDCEN;
          }
        }
        break;
    }
  }
}

}  // namespace casacore
