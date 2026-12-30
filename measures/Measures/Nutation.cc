// # Nutation.cc:  Nutation class
// # Copyright (C) 1995-1999,2002,2003,2004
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
#include <casacore/measures/Measures/Nutation.h>
#include <casacore/casa/Arrays/ArrayMath.h>
#include <casacore/casa/Arrays/Vector.h>
#include <casacore/casa/BasicSL/Constants.h>
#include <casacore/casa/System/AipsrcValue.h>
#include <casacore/measures/Measures/MeasIERS.h>
#include <casacore/measures/Measures/MeasTable.h>

#include <string>

namespace casacore {  // # NAMESPACE CASACORE - BEGIN

// # Constants
const double Nutation::INTV = 0.04;

// # Static data
unsigned int Nutation::myInterval_reg = 0;
unsigned int Nutation::myUseiers_reg = 0;
unsigned int Nutation::myUsejpl_reg = 0;

// # Constructors
Nutation::Nutation() : method_p(Nutation::STANDARD), lres_p(0) { fill(); }

Nutation::Nutation(const Nutation &other) { copy(other); }

Nutation::Nutation(NutationTypes type) : method_p(type), lres_p(0) { fill(); }

Nutation &Nutation::operator=(const Nutation &other) {
  if (this != &other) copy(other);
  return *this;
}

void Nutation::init() {
  method_p = Nutation::STANDARD;
  fill();
}

void Nutation::init(NutationTypes type) {
  method_p = type;
  fill();
}

void Nutation::copy(const Nutation &other) {
  method_p = other.method_p;
  checkEpoch_p = other.checkEpoch_p;
  checkDerEpoch_p = other.checkDerEpoch_p;
  eqeq_p = other.eqeq_p;
  deqeq_p = other.deqeq_p;
  neval_p = other.neval_p;
  deval_p = other.deval_p;
  for (unsigned int i = 0; i < 3; i++) {
    nval_p[i] = other.nval_p[i];
    dval_p[i] = other.dval_p[i];
  }
  for (int j = 0; j < 4; j++) {
    result_p[j] = other.result_p[j];
  }
}

// # Destructor
Nutation::~Nutation() {}

// # Operators
//  Calculate Nutation Euler angles
const Euler &Nutation::operator()(double epoch) {
  calcNut(epoch);
  lres_p++;
  lres_p %= 4;
  for (unsigned int i = 0; i < 3; ++i) result_p[lres_p](i) = nval_p[i];
  double dt = epoch - checkEpoch_p;
  if (dt != 0) {
    for (unsigned int i = 0; i < 3; ++i) result_p[lres_p](i) += dt * dval_p[i];
  }
  return result_p[lres_p];
}

// # Member functions

const Euler &Nutation::derivative(double epoch) {
  calcNut(epoch, true);
  lres_p++;
  lres_p %= 4;
  for (unsigned int i = 0; i < 3; i++) result_p[lres_p](i) = dval_p[i];
  return result_p[lres_p];
}

void Nutation::fill() {
  checkEpoch_p = 1e30;
  checkDerEpoch_p = 1e30;
  for (unsigned int i = 0; i < 4; i++) result_p[i].set(1, 3, 1);
  std::call_once(once_flag_, load_static_values);
}

void Nutation::load_static_values() {
  // Get interval and other switches
  myInterval_reg = AipsrcValue<double>::registerRC(std::string("measures.nutation.d_interval"),
                                                   Unit("d"), Unit("d"), Nutation::INTV);
  myUseiers_reg = AipsrcValue<bool>::registerRC(std::string("measures.nutation.b_useiers"), false);
  myUsejpl_reg = AipsrcValue<bool>::registerRC(std::string("measures.nutation.b_usejpl"), false);
}

void Nutation::refresh() {
  checkEpoch_p = 1e30;
  checkDerEpoch_p = 1e30;
}

double Nutation::eqox(double epoch) {
  calcNut(epoch);
  double dt = epoch - checkEpoch_p;
  if (dt == 0) return eqeq_p;
  return (eqeq_p + dt * deqeq_p);
}

double Nutation::derivativeEqox(double epoch) {
  calcNut(epoch, true);
  return deqeq_p;
}

double Nutation::eqoxCT(double epoch) {
  calcNut(epoch);
  double dt = epoch - checkEpoch_p;
  if (dt == 0) return neval_p;
  return neval_p + dt * deval_p;
}

double Nutation::derivativeEqoxCT(double epoch) {
  calcNut(epoch, true);
  return deval_p;
}

Quantity Nutation::getEqoxAngle(double epoch) { return Quantity(eqox(epoch), "rad"); }

Quantity Nutation::getEqoxAngle(double epoch, const Unit &unit) {
  return Quantity(eqox(epoch), "rad").get(unit);
}

void Nutation::calcNut(double time, bool calcDer) {
  // Calculate the nutation value at epoch
  double t = time;
  double epsilon = 1e-6;
  if (!calcDer) {
    epsilon = AipsrcValue<double>::get(Nutation::myInterval_reg);
  }
  bool renew = false;
  if (!nearAbs(time, checkEpoch_p, epsilon)) {
    checkEpoch_p = time;
    renew = true;
    double dEps = 0;
    double dPsi = 0;
    switch (method_p) {
      case B1950:
        t = (t - MeasData::MJDB1900) / MeasData::JDCEN;
        break;
      case IAU2000A:
      case IAU2000B:
        t = (t - MeasData::MJD2000) / MeasData::JDCEN;
        break;
      default:
        if (AipsrcValue<bool>::get(Nutation::myUseiers_reg)) {
          dPsi = MeasTable::dPsiEps(0, t);
          dEps = MeasTable::dPsiEps(1, t);
        }
        t = (t - MeasData::MJD2000) / MeasData::JDCEN;
        break;
    }
    Vector<double> fa(5), dfa(5);
    Vector<double> pfa(14), pdfa(14);
    double dtmp;
    nval_p[1] = double(0);
    nval_p[2] = double(0);
    neval_p = 0;
    switch (method_p) {
      case B1950: {
        nval_p[0] = MeasTable::fundArg1950(0)(t);  // eps0
        for (unsigned int i = 0; i < 5; i++) {
          fa(i) = MeasTable::fundArg1950(i + 1)(t);
        }
        std::shared_ptr<Matrix<double>> mul(MeasTable::mulSC1950(t, 1e-6));
        for (unsigned int i = 0; i < 69; i++) {
          dtmp = 0;
          for (unsigned int j = 0; j < 5; j++) {
            dtmp += MeasTable::mulArg1950(i)[j] * fa[j];
          }
          nval_p[1] += (*mul)(0, i) * sin(dtmp);
          nval_p[2] += (*mul)(1, i) * cos(dtmp);
        }
      } break;
      case IAU2000B: {
        nval_p[0] = MeasTable::fundArg2000(0)(t);  // eps0
        for (unsigned int i = 0; i < 5; i++) {
          fa(i) = MeasTable::fundArg2000(i + 1)(t);
        }
        std::shared_ptr<Matrix<double>> mul(MeasTable::mulSC2000B(t, 1e-6));
        for (int i = 76; i >= 0; --i) {
          dtmp = 0;
          for (unsigned int j = 0; j < 5; j++) {
            dtmp += MeasTable::mulArg2000B(i)[j] * fa[j];
          }
          nval_p[1] += (*mul)(0, i) * sin(dtmp);
          nval_p[2] += (*mul)(1, i) * cos(dtmp);
          nval_p[1] += (*mul)(4, i) * cos(dtmp);
          nval_p[2] += (*mul)(5, i) * sin(dtmp);
        }
        // Add an average for missing planetary precession terms
        nval_p[2] += 0.388e0 * C::arcsec * 1e-3;
        nval_p[1] -= 0.135e0 * C::arcsec * 1e-3;
      } break;
      case IAU2000A: {
        nval_p[0] = MeasTable::fundArg2000(0)(t);  // eps0
        for (unsigned int i = 0; i < 5; i++) {
          fa(i) = MeasTable::fundArg2000(i + 1)(t);
        }
        std::shared_ptr<Matrix<double>> mul(MeasTable::mulSC2000A(t, 1e-6));
        for (int i = 677; i >= 0; --i) {
          dtmp = 0;
          for (unsigned int j = 0; j < 5; j++) {
            dtmp += MeasTable::mulArg2000A(i)[j] * fa[j];
          }
          nval_p[1] += (*mul)(0, i) * sin(dtmp);
          nval_p[2] += (*mul)(1, i) * cos(dtmp);
          nval_p[1] += (*mul)(4, i) * cos(dtmp);
          nval_p[2] += (*mul)(5, i) * sin(dtmp);
        }
        for (unsigned int i = 0; i < 14; i++) {
          pfa(i) = MeasTable::planetaryArg2000(i)(t);
        }
        for (int i = 686; i >= 0; --i) {
          dtmp = 0;
          for (unsigned int j = 0; j < 14; j++) {
            dtmp += MeasTable::mulPlanArg2000A(i)[j] * pfa[j];
          }
          nval_p[1] += C::arcsec * 1e-7 *
                       (MeasTable::mulPlanSC2000A(i)[0] * sin(dtmp) +
                        MeasTable::mulPlanSC2000A(i)[1] * cos(dtmp));
          nval_p[2] += C::arcsec * 1e-7 *
                       (MeasTable::mulPlanSC2000A(i)[2] * sin(dtmp) +
                        MeasTable::mulPlanSC2000A(i)[3] * cos(dtmp));
        }
      } break;
      default:
        nval_p[0] = MeasTable::fundArg(0)(t);  // eps0
        if (AipsrcValue<bool>::get(Nutation::myUsejpl_reg)) {
          Vector<double> mypl = MeasTable::Planetary(MeasTable::NUTATION, checkEpoch_p);
          nval_p[1] = mypl[0];
          nval_p[2] = mypl[1];
        } else {
          for (unsigned int i = 0; i < 5; i++) {
            fa(i) = MeasTable::fundArg(i + 1)(t);
          }
          std::shared_ptr<Matrix<double>> mul(MeasTable::mulSC(t, 1e-6));
          for (unsigned int i = 0; i < 106; i++) {
            dtmp = 0;
            for (unsigned int j = 0; j < 5; j++) {
              dtmp += MeasTable::mulArg(i)[j] * fa[j];
            }
            nval_p[1] += (*mul)(0, i) * sin(dtmp);
            nval_p[2] += (*mul)(1, i) * cos(dtmp);
          }
        }
        ///      cout <<"nval_p="<< nval_p[0]<<' '<<nval_p[1] << ' '<<nval_p[2]<<'
        ///      '<<nval_p[3]<<endl;
        nval_p[2] += dEps;
        nval_p[1] += dPsi;
        break;
    }
    nval_p[1] = -nval_p[1];
    nval_p[2] = -nval_p[0] - nval_p[2];
    eqeq_p = -nval_p[1] * cos(nval_p[2]);
    // Complimentary terms equation of equinoxes
    switch (method_p) {
      case IAU2000B:
        for (unsigned int i = 0; i < 14; i++) {
          pfa(i) = MeasTable::planetaryArg2000(i)(t);
        }
        CASACORE_FALLTHROUGH;
      case IAU2000A:
        neval_p = 0;
        for (int i = 32; i >= 0; --i) {
          dtmp = 0;
          for (unsigned int j = 0; j < 14; j++) {
            dtmp += MeasTable::mulArgEqEqCT2000(i)[j] * pfa[j];
          }
          neval_p += MeasTable::mulSCEqEqCT2000(i)[0] * sin(dtmp);
          neval_p += MeasTable::mulSCEqEqCT2000(i)[1] * cos(dtmp);
        }
        dtmp = 0;
        for (unsigned int j = 0; j < 14; j++) {
          dtmp += MeasTable::mulArgEqEqCT2000(33)[j] * pfa[j];
        }
        neval_p += t * MeasTable::mulSCEqEqCT2000(33)[0] * sin(dtmp);
        neval_p += t * MeasTable::mulSCEqEqCT2000(33)[1] * cos(dtmp);
        neval_p *= C::arcsec;
        eqeq_p += neval_p;
        break;
      default:
        break;
    }
  }
  if ((renew && calcDer) || (!renew && calcDer && checkEpoch_p != checkDerEpoch_p) ||
      (!renew && !calcDer && t != checkEpoch_p && checkEpoch_p != checkDerEpoch_p)) {
    t = checkEpoch_p;
    checkDerEpoch_p = t;
    switch (method_p) {
      case B1950:
        t = (t - MeasData::MJDB1900) / MeasData::JDCEN;
        break;
      case IAU2000A:
      case IAU2000B:
        t = (t - MeasData::MJD2000) / MeasData::JDCEN;
        break;
      default:
        t = (t - MeasData::MJD2000) / MeasData::JDCEN;
        break;
    }
    Vector<double> fa(5), dfa(5);
    Vector<double> pfa(14), pdfa(14);
    double dtmp, ddtmp;
    dval_p[1] = double(0);
    dval_p[2] = double(0);
    deval_p = 0;
    switch (method_p) {
      case B1950: {
        dval_p[0] = (MeasTable::fundArg1950(0).derivative())(t) / MeasData::JDCEN;
        for (unsigned int i = 0; i < 5; i++) {
          fa(i) = MeasTable::fundArg1950(i + 1)(t);
          dfa(i) = (MeasTable::fundArg1950(i + 1).derivative())(t);
        }
        std::shared_ptr<Matrix<double>> mul(MeasTable::mulSC1950(t, 1e-6));
        for (unsigned int i = 0; i < 69; i++) {
          dtmp = ddtmp = 0;
          for (unsigned int j = 0; j < 5; j++) {
            dtmp += MeasTable::mulArg1950(i)[j] * fa[j];
            ddtmp += MeasTable::mulArg1950(i)[j] * dfa[j];
          }
          dval_p[1] += (*mul)(2, i) * sin(dtmp) + (*mul)(0, i) * cos(dtmp) * ddtmp;
          dval_p[2] += (*mul)(3, i) * cos(dtmp) - (*mul)(1, i) * sin(dtmp) * ddtmp;
        }
      } break;
      case IAU2000B: {
        dval_p[0] = (MeasTable::fundArg2000(0).derivative())(t) / MeasData::JDCEN;
        for (unsigned int i = 0; i < 5; i++) {
          fa(i) = MeasTable::fundArg2000(i + 1)(t);
          dfa(i) = (MeasTable::fundArg2000(i + 1).derivative())(t);
        }
        std::shared_ptr<Matrix<double>> mul(MeasTable::mulSC2000B(t, 1e-6));
        for (int i = 76; i >= 0; --i) {
          dtmp = ddtmp = 0;
          for (unsigned int j = 0; j < 5; j++) {
            dtmp += MeasTable::mulArg2000B(i)[j] * fa[j];
            ddtmp += MeasTable::mulArg2000B(i)[j] * dfa[j];
          }
          dval_p[1] += (*mul)(2, i) * sin(dtmp) + (*mul)(0, i) * cos(dtmp) * ddtmp;
          dval_p[2] += (*mul)(3, i) * cos(dtmp) - (*mul)(1, i) * sin(dtmp) * ddtmp;
        }
      }
      // Add an average for missing planetary precession terms
      break;
      case IAU2000A: {
        dval_p[0] = (MeasTable::fundArg2000(0).derivative())(t) / MeasData::JDCEN;
        for (unsigned int i = 0; i < 5; i++) {
          fa(i) = MeasTable::fundArg2000(i + 1)(t);
          dfa(i) = (MeasTable::fundArg2000(i + 1).derivative())(t);
        }
        std::shared_ptr<Matrix<double>> mul(MeasTable::mulSC2000A(t, 1e-6));
        for (int i = 677; i >= 0; --i) {
          dtmp = ddtmp = 0;
          for (unsigned int j = 0; j < 5; j++) {
            dtmp += MeasTable::mulArg2000A(i)[j] * fa[j];
            ddtmp += MeasTable::mulArg2000A(i)[j] * dfa[j];
          }
          dval_p[1] += (*mul)(2, i) * sin(dtmp) + (*mul)(0, i) * cos(dtmp) * ddtmp;
          dval_p[2] += (*mul)(3, i) * cos(dtmp) - (*mul)(1, i) * sin(dtmp) * ddtmp;
        }
        for (unsigned int i = 0; i < 14; i++) {
          pfa(i) = MeasTable::planetaryArg2000(i)(t);
          pdfa(i) = (MeasTable::planetaryArg2000(i).derivative())(t);
        }
        for (int i = 686; i >= 0; --i) {
          dtmp = ddtmp = 0;
          for (unsigned int j = 0; j < 14; j++) {
            dtmp += MeasTable::mulPlanArg2000A(i)[j] * pfa[j];
            ddtmp += MeasTable::mulPlanArg2000A(i)[j] * pdfa[j];
          }
          dval_p[1] += C::arcsec * 1e-7 *
                       (MeasTable::mulPlanSC2000A(i)[0] * cos(dtmp) -
                        MeasTable::mulPlanSC2000A(i)[1] * sin(dtmp) * ddtmp);
          dval_p[2] += C::arcsec * 1e-7 *
                       (MeasTable::mulPlanSC2000A(i)[2] * cos(dtmp) -
                        MeasTable::mulPlanSC2000A(i)[3] * sin(dtmp) * ddtmp);
        }
      } break;
      default:
        dval_p[0] = (MeasTable::fundArg(0).derivative())(t) / MeasData::JDCEN;
        if (AipsrcValue<bool>::get(Nutation::myUsejpl_reg)) {
          Vector<double> mypl = MeasTable::Planetary(MeasTable::NUTATION, checkEpoch_p);
          dval_p[1] = mypl[2] * MeasData::JDCEN;
          dval_p[2] = mypl[3] * MeasData::JDCEN;
        } else {
          for (unsigned int i = 0; i < 5; i++) {
            fa(i) = MeasTable::fundArg(i + 1)(t);
            dfa(i) = (MeasTable::fundArg(i + 1).derivative())(t);
          }
          std::shared_ptr<Matrix<double>> mul(MeasTable::mulSC(t, 1e-6));
          for (unsigned int i = 0; i < 106; i++) {
            dtmp = ddtmp = 0;
            for (unsigned int j = 0; j < 5; j++) {
              dtmp += MeasTable::mulArg(i)[j] * fa[j];
              ddtmp += MeasTable::mulArg(i)[j] * dfa[j];
            }
            dval_p[1] += (*mul)(2, i) * sin(dtmp) + (*mul)(0, i) * cos(dtmp) * ddtmp;
            dval_p[2] += (*mul)(3, i) * cos(dtmp) - (*mul)(1, i) * sin(dtmp) * ddtmp;
          }
        }
        ///      cout <<"dval_p="<< dval_p[0]<<' '<<dval_p[1] << ' '<<dval_p[2]<<'
        ///      '<<dval_p[3]<<endl;
        break;
    }
    dval_p[1] = -dval_p[1] / MeasData::JDCEN;
    dval_p[2] = -dval_p[0] - dval_p[2] / MeasData::JDCEN;
    deqeq_p = -dval_p[1] * cos(nval_p[2]) + nval_p[1] * sin(nval_p[2]) * dval_p[2];
    // Complimentary terms equation of equinoxes
    switch (method_p) {
      case IAU2000B:
        for (unsigned int i = 0; i < 14; i++) {
          pfa(i) = MeasTable::planetaryArg2000(i)(t);
          pdfa(i) = (MeasTable::planetaryArg2000(i).derivative())(t);
        }
        CASACORE_FALLTHROUGH;
      case IAU2000A:
        neval_p = deval_p = 0;
        for (int i = 32; i >= 0; --i) {
          dtmp = ddtmp = 0;
          for (unsigned int j = 0; j < 14; j++) {
            dtmp += MeasTable::mulArgEqEqCT2000(i)[j] * pfa[j];
            ddtmp += MeasTable::mulPlanArg2000A(i)[j] * pdfa[j];
          }
          deval_p += MeasTable::mulSCEqEqCT2000(i)[0] * cos(dtmp) -
                     MeasTable::mulSCEqEqCT2000(i)[1] * sin(dtmp) * ddtmp;
        }
        dtmp = ddtmp = 0;
        for (unsigned int j = 0; j < 14; j++) {
          dtmp += MeasTable::mulArgEqEqCT2000(33)[j] * pfa[j];
          ddtmp += MeasTable::mulPlanArg2000A(33)[j] * pdfa[j];
        }
        deval_p += MeasTable::mulSCEqEqCT2000(33)[0] * cos(dtmp) -
                   MeasTable::mulSCEqEqCT2000(33)[1] * sin(dtmp) * ddtmp;
        eqeq_p += neval_p;
        ///      deqeq_p += deval_p*...;
        break;
      default:
        break;
    }
  }
}

}  // namespace casacore
