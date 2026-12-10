// # MVAngle.cc: Class to handle angle type conversions and I/O
// # Copyright (C) 1996,1997,1998,1999,2000,2001,2002,2003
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
#include <casacore/casa/Quanta/MVAngle.h>
#include <casacore/casa/sstream.h>
#include <casacore/casa/iomanip.h>
#include <casacore/casa/BasicMath/Math.h>
#include <casacore/casa/Quanta/QMath.h>
#include <casacore/casa/Utilities/MUString.h>
#include <casacore/casa/System/AppInfo.h>

#include <string>
//
#include <casacore/casa/Logging/LogIO.h>
namespace casacore {  // # NAMESPACE CASACORE - BEGIN

// MVAngle class
// # Static members
MVAngle::Format MVAngle::defaultFormat = MVAngle::Format();
MVAngle::Format MVAngle::interimFormat = MVAngle::Format();
bool MVAngle::interimSet = false;

// # Constructors
MVAngle::MVAngle() : val(0) {}

MVAngle::MVAngle(double d) : val(d) {}

MVAngle::MVAngle(const MVAngle &other) : val(other.val) {}

MVAngle::MVAngle(const Quantity &other) {
  static const double factor = C::circle / C::day;
  val = other.getBaseValue();
  if (other.check(UnitVal::ANGLE)) {
  } else {
    other.assure(UnitVal::TIME);
    val *= factor;
  }
}

MVAngle &MVAngle::operator=(const MVAngle &other) {
  if (this != &other) {
    val = other.val;
  }
  return *this;
}

// Destructor
MVAngle::~MVAngle() {}

// Operators
MVAngle::operator double() const { return val; }

const MVAngle &MVAngle::operator()() { return (operator()(-0.5)); }

const MVAngle &MVAngle::operator()(double norm) {
  double t = val / (2.0 * M_PI) - norm;
  if (t < 0 || t >= 1) {
    // Next statement necessary for Linux gnu; val -= expr; gives incorrect
    // result of order 2e-11
    double df = std::floor(t) * (2.0 * M_PI);
    val -= df;  /// val - = std::floor(t)*(2.0*M_PI);
  }
  return *this;
}

const MVAngle &MVAngle::operator()(const MVAngle &norm) {
  return (operator()(norm.circle() - 0.5));
}

// Member functions
MVAngle MVAngle::coAngle() const {
  MVAngle t = M_PI_2 - val;
  return (t());
}

double MVAngle::radian() const { return val; }

double MVAngle::degree() const { return val / C::degree; }

double MVAngle::circle() const { return val / C::circle; }

Quantity MVAngle::get() const { return Quantity(val, "rad"); }

Quantity MVAngle::get(const Unit &inunit) const {
  if (inunit.getValue() == UnitVal::TIME) {
    return Quantity(circle(), "d").get(inunit);
  }
  return Quantity(val, "rad").get(inunit);
}

MVAngle::Format MVAngle::setFormat(MVAngle::formatTypes intyp, unsigned int inprec) {
  Format tmp = MVAngle::defaultFormat;
  MVAngle::defaultFormat.typ = intyp;
  MVAngle::defaultFormat.prec = inprec;
  MVAngle::interimSet = false;
  return tmp;
}

MVAngle::Format MVAngle::setFormat(unsigned int intyp, unsigned int inprec) {
  return setFormat((MVAngle::formatTypes)intyp, inprec);
}

MVAngle::Format MVAngle::setFormat(unsigned int inprec) {
  return setFormat(MVAngle::ANGLE, inprec);
}

MVAngle::Format MVAngle::setFormat(const MVAngle::Format &form) {
  Format tmp = MVAngle::defaultFormat;
  MVAngle::defaultFormat = form;
  MVAngle::interimSet = false;
  return tmp;
}

MVAngle::Format MVAngle::getFormat() { return MVAngle::defaultFormat; }

MVAngle::formatTypes MVAngle::giveMe(const std::string &in) {
  const int N_name = 6;
  static const std::string tab[N_name] = {"ANGLE", "TIME", "CLEAN", "NO_D", "NO_DM", "DIG2"};
  static const MVAngle::formatTypes nam[N_name] = {MVAngle::ANGLE, MVAngle::TIME,  MVAngle::CLEAN,
                                                   MVAngle::NO_D,  MVAngle::NO_DM, MVAngle::DIG2};
  int t = MUString::minimaxNC(in, N_name, tab);
  return (t < N_name ? nam[t] : (MVAngle::formatTypes)0);
}

std::string MVAngle::string() const {
  if (MVAngle::interimSet) {
    MVAngle::interimSet = false;
    return string(MVAngle::interimFormat);
  }
  return string(MVAngle::defaultFormat);
}

std::string MVAngle::string(unsigned int inprec) const { return string(MVAngle::Format(inprec)); }

std::string MVAngle::string(MVAngle::formatTypes intyp, unsigned int inprec) const {
  return string(MVAngle::Format(intyp, inprec));
}

std::string MVAngle::string(unsigned int intyp, unsigned int inprec) const {
  return string(MVAngle::Format(intyp, inprec));
}

std::string MVAngle::string(const MVAngle::Format &form) const {
  ostringstream oss;
  print(oss, form);
  return oss.str();
}

double MVAngle::timeZone() { return AppInfo::timeZone(); }

void MVAngle::print(ostream &oss, const MVAngle::Format &form) const { print(oss, form, false); }

void MVAngle::print(ostream &oss, const MVAngle::Format &form, bool loc) const {
  unsigned int inprec = form.prec;
  unsigned int intyp = form.typ;
  unsigned int i1 = intyp & ~MVAngle::MOD_MASK;
  double t, t1;
  char sep1, sep2 = 'm';
  if (i1 == MVAngle::ANGLE) {
    t = val / C::degree;
    if ((intyp & MVAngle::ALPHA) == MVAngle::ALPHA) {
      sep1 = 'd';
    } else {
      sep1 = '.';
      sep2 = '.';
    }
  } else {
    if (loc) {
      t = MVAngle::timeZone() * 24.0;
    } else {
      t = val / C::circle;
      t = (t - std::floor(t)) * 24.;
      if (((intyp & MVAngle::DIG2) == MVAngle::DIG2) && t > 12) {
        t -= 24.0;
      }
    }
    if ((intyp & MVAngle::ALPHA) == MVAngle::ALPHA) {
      sep1 = 'h';
    } else {
      sep1 = ':';
      sep2 = ':';
    }
  }
  if (inprec == 0) inprec = oss.precision();
  char sfill = oss.fill();
  t1 = 1.0;
  if (inprec > 2) t1 /= 60.;
  if (inprec > 4) t1 /= 60.;
  // The next (Double)s necessary for wrong choice of pow
  if (inprec > 6) t1 /= std::pow(double(10), double(inprec - 6));
  if (i1 == MVAngle::ANGLE || ((intyp & MVAngle::DIG2) == MVAngle::DIG2)) {
    if (t < 0) {
      oss << '-';
    } else if ((intyp & MVAngle::CLEAN) != MVAngle::CLEAN ||
               ((intyp & MVAngle::DIG2) == MVAngle::DIG2)) {
      oss << '+';
    } else {
      oss << ' ';
    }
  }
  // The next 0.1 necessary for some rounding errors
  t = std::abs((std::floor(std::abs(t) / t1 + 0.5) + 0.1) * t1);
  int h = ifloor(t);
  if ((intyp & MVAngle::NO_D) != MVAngle::NO_D) {
    if (i1 == MVAngle::ANGLE) {
      if ((intyp & MVAngle::DIG2) != MVAngle::DIG2) {
        if (h > 999) {
          oss << "***";
        } else if ((intyp & MVAngle::CLEAN) != MVAngle::CLEAN) {
          oss << setfill('0') << setw(3) << h;
        } else {
          oss << setfill(' ') << setw(3) << h;
        }
      } else {
        if (h > 99) {
          oss << "**";
        } else if ((intyp & MVAngle::CLEAN) != MVAngle::CLEAN) {
          oss << setfill('0') << setw(2) << h;
        } else {
          oss << setfill(' ') << setw(2) << h;
        }
      }
    } else {
      if (h > 99) {
        oss << "**";
      } else {
        oss << setfill('0') << setw(2) << h;
      }
    }
    if ((inprec > 2) || ((intyp & MVAngle::CLEAN) != MVAngle::CLEAN)) {
      oss << sep1;
    }
  } else if ((intyp & MVAngle::CLEAN) != MVAngle::CLEAN) {
    oss << sep1;
  }
  if (inprec > 2) {
    t = std::fmod(t, 1.0) * 60.;
    h = ifloor(t);
    if ((intyp & MVAngle::NO_DM) != MVAngle::NO_DM) {
      oss << setfill('0') << setw(2) << h;
      if ((inprec > 4) || ((intyp & MVAngle::CLEAN) != MVAngle::CLEAN)) {
        oss << sep2;
      }
    } else if ((intyp & MVAngle::CLEAN) != MVAngle::CLEAN) {
      oss << sep2;
    }
  } else if ((intyp & MVAngle::CLEAN) != MVAngle::CLEAN) {
    oss << sep2;
  }
  if (inprec > 4 && inprec < 7) {
    t = std::fmod(t, 1.0) * 60.;
    h = ifloor(t);
    oss << setfill('0') << setw(2) << h;
  }
  if (inprec > 6) {
    t = std::abs((std::fmod(t, 1.0) - 6.0 * t1) * 60.);
    // The following was necessary since abs(0) becomes -0 (Solaris at least)
    if (t <= 0.0) t = 0;
    int oprec = oss.precision();
    ios::fmtflags oldb = oss.setf(ios::fixed, ios::floatfield);
    oss << setfill('0') << setprecision(inprec - 6) << setw(inprec - 3) << t << setprecision(oprec);
    oss.setf(oldb, ios::floatfield);
  }
  if ((intyp & MVAngle::FITS) == MVAngle::FITS) {
    if ((intyp & MVAngle::LOCAL) == MVAngle::LOCAL) {
      MVAngle my = MVAngle::timeZone() * C::circle;
      my.print(oss, MVAngle::Format(MVAngle::TIME_CLEAN | MVAngle::DIG2, 4), true);
    }
  }
  oss.fill(sfill);
}

const MVAngle &MVAngle::binorm(double norm) {
  double t = val / M_PI - norm;
  if (t < 0 || t >= 1) {
    double df = std::floor(t) * M_PI;
    val -= df;
  }
  return *this;
}

bool MVAngle::unitString(UnitVal &uv, std::string &us, MUString &in) {
  in.skipBlank();
  us = in.get();
  return UnitVal::check(in.get(), uv);
}

bool MVAngle::handleReadError(MUString &in, bool throwExcp) {
  if (throwExcp) {
    throw AipsError("Invalid date/time '" + std::string(in.get(0)) + "', invalid char about pos " +
                    std::to_string(in.getPtr()));
  }
  in.pop();
  return false;
}

bool MVAngle::read(Quantity &res, MUString &in, bool chk) { return read(res, in, chk, false); }
bool MVAngle::read(Quantity &res, MUString &in, bool chk, bool throwExcp) {
  LogIO os(LogOrigin("MVAngle", "read()", WHERE));
  res = Quantity(0.0, "rad");
  in.skipBlank();
  in.push();  // Save position
  double s = in.getSign();
  double r = in.getuInt();
  int tp = 0;
  if (in.testChar('.')) {
    in.skipChar();
    double r1 = in.getuInt();
    if (in.testChar('.')) {
      in.skipChar();
      r += r1 / 60.0 + in.getDouble() / 3600.0;
      r *= s;
      tp = 4;
    }
  } else if (in.tSkipOneCharNC('d')) {
    tp = 1;
  } else if (in.tSkipOneCharNC('h')) {
    tp = 2;
  } else if (in.tSkipOneChar(':')) {
    tp = 3;
  }
  switch (tp) {
    case 1:
    case 2:
    case 3: {
      if (in.testCharNC('m') || in.testCharNC(':')) {
        tp = 0;
      } else {
        char tc = 'm';
        if (tp == 3) tc = ':';
        in.push();
        double r1 = in.getuInt();
        // Test if : or m is given.
        // If not, something like 11:23 was given which cannot be followed by
        // a dot (otherwise decimal minutes would be given).
        // Also a slash and alpha are not possible after 11:23.
        // However, Z is accepted because it is the UTC time zone designator.
        // The reason is that Quantum::read first tries to read a string as an
        // MVAngle, thereafter as MVTime, and finally as value+unit.
        // So MVAngle::read has to be very strict in what it accepts to avoid
        // that it does not accept something that is meant to be something else.
        if (in.tSkipOneCharNC(tc)) {
          r += r1 / 60.0 + in.getDouble() / 3600.;
          if (tp != 3) in.tSkipOneCharNC('s');
        } else if (tp == 3 && (in.testChar('Z') ||
                               (!in.testChar('.') && !in.testChar('/') && !in.testAlpha()))) {
          r += r1 / 60.0;
        } else if (!(tp == 1 && r1 == 0 && !in.testChar('.') && !in.testChar('/'))) {
          // Accept something like 10d (meaning 10deg).
          // Normally the d in 10d would be a unit (day), but in this way
          // it is accepted as 10deg (which is what people wanted).
          // Note: 10.d is 10 days.
          tp = 0;
        }
        in.unpush();
        r *= s;
      }
    } break;

    default:
      break;
  }

  if (chk) {
    in.skipBlank();
    if (!in.eos()) tp = 0;  // incorrect
  }
  switch (tp) {
    case 1:
    case 4:
      res = Quantity(r, "deg");
      break;

    case 2:
    case 3:
      res = Quantity(Quantity(r / 240., "h").getBaseValue(), "deg");
      break;

    default:
      return handleReadError(in, throwExcp);
      break;
  }
  in.unpush();
  return true;
}

bool MVAngle::read(Quantity &res, const std::string &in, bool chk) { return read(res, in, chk, false); }
bool MVAngle::read(Quantity &res, const std::string &in, bool chk, bool throwExcp) {
  MUString tmp(in);  // Pointed non-const String
  if (!MVAngle::read(res, tmp, chk, throwExcp)) {
    double r = tmp.getDouble();
    UnitVal u;
    std::string us;
    if (!MVAngle::unitString(u, us, tmp)) {
      return handleReadError(tmp, throwExcp);
    }
    if (u == UnitVal::NODIM) {
      res = Quantity(r, "rad");
    } else if (u == UnitVal::ANGLE) {
      res = Quantity(r, us);
    } else if (u == UnitVal::TIME) {
      res = Quantity(Quantity(r / 240., us).getBaseValue(), "deg");
    } else {
      return handleReadError(tmp, throwExcp);
    }
  }
  return true;
}

ostream &operator<<(ostream &os, const MVAngle &meas) {
  if (MVAngle::interimSet) {
    MVAngle::interimSet = false;
    meas.print(os, MVAngle::interimFormat);
  } else {
    meas.print(os, MVAngle::defaultFormat);
  }
  return os;
}

istream &operator>>(istream &is, MVAngle &meas) {
  std::string str;
  is >> str;
  if (ios::failbit & is.rdstate()) return is;
  Quantity t;
  if (MVAngle::read(t, str)) {
    meas = MVAngle(t)();
  } else {
    is.clear(ios::failbit | is.rdstate());
  }
  return is;
}

ostream &operator<<(ostream &os, const MVAngle::Format &form) {
  MVAngle::interimFormat = form;
  MVAngle::interimSet = true;
  return os;
}

}  // namespace casacore
