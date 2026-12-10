// # MEarthMagnetic.cc: A Measure: Magnetic field on Earth
// # Copyright (C) 1995-1999,2000,2001,2002,2004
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
#include <casacore/measures/Measures/MEarthMagnetic.h>
#include <casacore/casa/Exceptions.h>
#include <casacore/casa/Utilities/Assert.h>
#include <casacore/casa/Arrays/Vector.h>
#include <casacore/casa/BasicMath/Math.h>
#include <casacore/casa/BasicSL/Constants.h>
#include <casacore/casa/Quanta/RotMatrix.h>
#include <casacore/casa/Quanta/Euler.h>
#include <casacore/casa/Quanta/MVPosition.h>
#include <casacore/casa/Quanta/MVDirection.h>
#include <casacore/casa/Quanta/QMath.h>

#include <string>

namespace casacore {  // # NAMESPACE CASACORE - BEGIN

// # Constructors
MEarthMagnetic::MEarthMagnetic() : MeasBase<MVEarthMagnetic, MEarthMagnetic::Ref>() {}

MEarthMagnetic::MEarthMagnetic(const MVEarthMagnetic &dt)
    : MeasBase<MVEarthMagnetic, MEarthMagnetic::Ref>(dt, MEarthMagnetic::DEFAULT) {}

MEarthMagnetic::MEarthMagnetic(const MVEarthMagnetic &dt, const MEarthMagnetic::Ref &rf)
    : MeasBase<MVEarthMagnetic, MEarthMagnetic::Ref>(dt, rf) {}

MEarthMagnetic::MEarthMagnetic(const MVEarthMagnetic &dt, MEarthMagnetic::Types rf)
    : MeasBase<MVEarthMagnetic, MEarthMagnetic::Ref>(dt, rf) {}

MEarthMagnetic::MEarthMagnetic(const Measure *dt)
    : MeasBase<MVEarthMagnetic, MEarthMagnetic::Ref>(dt) {}

MEarthMagnetic::MEarthMagnetic(const MeasValue *dt)
    : MeasBase<MVEarthMagnetic, MEarthMagnetic::Ref>(*(MVEarthMagnetic *)dt,
                                                     MEarthMagnetic::DEFAULT) {}

MEarthMagnetic::MEarthMagnetic(const MEarthMagnetic::Ref &rf)
    : MeasBase<MVEarthMagnetic, MEarthMagnetic::Ref>(rf) {}

MEarthMagnetic::MEarthMagnetic(const MEarthMagnetic &other)
    : MeasBase<MVEarthMagnetic, MEarthMagnetic::Ref>(other) {}

MEarthMagnetic &MEarthMagnetic::operator=(const MEarthMagnetic &other) {
  if (this != &other) {
    MeasBase<MVEarthMagnetic, MEarthMagnetic::Ref> &This = *this;
    const MeasBase<MVEarthMagnetic, MEarthMagnetic::Ref> &Other = other;
    This = Other;
  }
  return *this;
}

// # Destructor
MEarthMagnetic::~MEarthMagnetic() {}

// # Operators

// # Member functions

const std::string &MEarthMagnetic::tellMe() const { return MEarthMagnetic::showMe(); }

const std::string &MEarthMagnetic::showMe() {
  static const std::string name("EarthMagnetic");
  return name;
}

void MEarthMagnetic::assure(const Measure &in) {
  if (!dynamic_cast<const MEarthMagnetic *>(&in)) {
    throw(AipsError("Illegal Measure type argument: " + MEarthMagnetic::showMe()));
  }
}

MEarthMagnetic::Types MEarthMagnetic::castType(unsigned int tp) {
  MEarthMagnetic::checkMyTypes();
  if ((tp & MEarthMagnetic::EXTRA) == 0) {
    AlwaysAssert(tp < MEarthMagnetic::N_Types, AipsError);
  } else {
    AlwaysAssert((tp & ~MEarthMagnetic::EXTRA) < (MEarthMagnetic::N_Models - MEarthMagnetic::IGRF),
                 AipsError);
  }
  return static_cast<MEarthMagnetic::Types>(tp);
}

const std::string &MEarthMagnetic::showType(MEarthMagnetic::Types tp) {
  static const std::string tname[MEarthMagnetic::N_Types] = {
      "J2000",    "JMEAN",     "JTRUE",     "APP",      "B1950",   "BMEAN",     "BTRUE",
      "GALACTIC", "HADEC",     "AZEL",      "AZELSW",   "AZELGEO", "AZELSWGEO", "JNAT",
      "ECLIPTIC", "MECLIPTIC", "TECLIPTIC", "SUPERGAL", "ITRF",    "TOPO",      "ICRS"};
  static const std::string pname[MEarthMagnetic::N_Models - MEarthMagnetic::IGRF] = {"IGRF"};

  MEarthMagnetic::checkMyTypes();
  if ((tp & MEarthMagnetic::EXTRA) == 0) return tname[tp];
  return pname[tp & ~MEarthMagnetic::EXTRA];
}

const std::string &MEarthMagnetic::showType(unsigned int tp) {
  return MEarthMagnetic::showType(MEarthMagnetic::castType(tp));
}

const std::string *MEarthMagnetic::allMyTypes(int &nall, int &nextra, const unsigned int *&typ) {
  static const int N_name = 24;
  static const int N_extra = 0;
  static const std::string tname[N_name] = {"J2000",  "JMEAN",    "JTRUE",     "APP",       "B1950",
                                       "BMEAN",  "BTRUE",    "GALACTIC",  "HADEC",     "AZEL",
                                       "AZELSW", "AZELNE",   "AZELGEO",   "AZELSWGEO", "AZELNEGEO",
                                       "JNAT",   "ECLIPTIC", "MECLIPTIC", "TECLIPTIC", "SUPERGAL",
                                       "ITRF",   "TOPO",     "ICRS",      "IGRF"};

  static const unsigned int oname[N_name] = {
      MEarthMagnetic::J2000,     MEarthMagnetic::JMEAN,     MEarthMagnetic::JTRUE,
      MEarthMagnetic::APP,       MEarthMagnetic::B1950,     MEarthMagnetic::BMEAN,
      MEarthMagnetic::BTRUE,     MEarthMagnetic::GALACTIC,  MEarthMagnetic::HADEC,
      MEarthMagnetic::AZEL,      MEarthMagnetic::AZELSW,    MEarthMagnetic::AZEL,
      MEarthMagnetic::AZELGEO,   MEarthMagnetic::AZELSWGEO, MEarthMagnetic::AZELGEO,
      MEarthMagnetic::JNAT,      MEarthMagnetic::ECLIPTIC,  MEarthMagnetic::MECLIPTIC,
      MEarthMagnetic::TECLIPTIC, MEarthMagnetic::SUPERGAL,  MEarthMagnetic::ITRF,
      MEarthMagnetic::TOPO,      MEarthMagnetic::ICRS,      MEarthMagnetic::IGRF};

  MEarthMagnetic::checkMyTypes();
  nall = N_name;
  nextra = N_extra;
  typ = oname;
  return tname;
}

const std::string *MEarthMagnetic::allTypes(int &nall, int &nextra, const unsigned int *&typ) const {
  return MEarthMagnetic::allMyTypes(nall, nextra, typ);
}

bool MEarthMagnetic::getType(MEarthMagnetic::Types &tp, const std::string &in) {
  const unsigned int *oname;
  int nall, nex;
  const std::string *tname = MEarthMagnetic::allMyTypes(nall, nex, oname);

  int i = Measure::giveMe(in, nall, tname);

  if (i >= nall)
    return false;
  else
    tp = static_cast<MEarthMagnetic::Types>(oname[i]);
  return true;
}

void MEarthMagnetic::checkTypes() const { MEarthMagnetic::checkMyTypes(); }

void MEarthMagnetic::checkMyTypes() {
  // Multiple threads could execute this, but that is harmless.
  static bool first(true);
  if (first) {
    first = false;
    int nall, nex;
    const unsigned int *typ;
    const std::string *const tps = MEarthMagnetic::allMyTypes(nall, nex, typ);
    MEarthMagnetic::Types tp;
    for (int i = 0; i < nall; i++) {
      AlwaysAssert(MEarthMagnetic::getType(tp, MEarthMagnetic::showType(typ[i])) &&
                       tp == int(typ[i]) && MEarthMagnetic::getType(tp, tps[i]) &&
                       tp == int(typ[i]),
                   AipsError);
    }
    for (int i = 0; i < N_Types; i++) {
      AlwaysAssert(MEarthMagnetic::getType(tp, MEarthMagnetic::showType(i)) && tp == i, AipsError);
    }
    for (int i = IGRF; i < N_Models; i++) {
      AlwaysAssert(MEarthMagnetic::getType(tp, MEarthMagnetic::showType(i)) && tp == i, AipsError);
    }
  }
}

bool MEarthMagnetic::giveMe(MEarthMagnetic::Ref &mr, const std::string &in) {
  MEarthMagnetic::Types tp;
  if (MEarthMagnetic::getType(tp, in))
    mr = MEarthMagnetic::Ref(tp);
  else {
    mr = MEarthMagnetic::Ref();
    return false;
  }
  return true;
}

bool MEarthMagnetic::setOffset(const Measure &in) {
  if (!dynamic_cast<const MEarthMagnetic *>(&in)) return false;
  ref.set(in);
  return true;
}

bool MEarthMagnetic::setRefString(const std::string &in) {
  MEarthMagnetic::Types tp;
  if (MEarthMagnetic::getType(tp, in)) {
    ref.setType(tp);
    return true;
  }
  ref.setType(MEarthMagnetic::DEFAULT);
  return false;
}

const std::string &MEarthMagnetic::getDefaultType() const {
  return MEarthMagnetic::showType(MEarthMagnetic::DEFAULT);
}

std::string MEarthMagnetic::getRefString() const { return MEarthMagnetic::showType(ref.getType()); }

bool MEarthMagnetic::isModel() const { return ((ref.getType() & MEarthMagnetic::EXTRA) != 0); }

Quantum<Vector<double>> MEarthMagnetic::get(const Unit &inunit) const {
  return Quantum<Vector<double>>(data.getValue(), "T").get(inunit);
}

Quantum<Vector<double>> MEarthMagnetic::getAngle() const { return (data.getAngle()); }

Quantum<Vector<double>> MEarthMagnetic::getAngle(const Unit &inunit) const {
  return (data.getAngle(inunit));
}

Measure *MEarthMagnetic::clone() const { return (new MEarthMagnetic(*this)); }

}  // namespace casacore
