// # MDoppler.cc: A Measure: Doppler shift
// # Copyright (C) 1995,1996,1997,1998,1999,2000,2001,2003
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
#include <casacore/measures/Measures/MDoppler.h>
#include <casacore/casa/Arrays/Vector.h>
#include <casacore/casa/IO/ArrayIO.h>
#include <casacore/casa/Quanta/MVFrequency.h>
#include <casacore/casa/Quanta/Quantum.h>
#include <casacore/casa/Utilities/Assert.h>

#include <string>

namespace casacore {  // # NAMESPACE CASACORE - BEGIN

// # Constructors
MDoppler::MDoppler() : MeasBase<MVDoppler, MDoppler::Ref>() {}

MDoppler::MDoppler(const MVDoppler &dt)
    : MeasBase<MVDoppler, MDoppler::Ref>(dt, MDoppler::DEFAULT) {}

MDoppler::MDoppler(const MVDoppler &dt, const MDoppler::Ref &rf)
    : MeasBase<MVDoppler, MDoppler::Ref>(dt, rf) {}

MDoppler::MDoppler(const MVDoppler &dt, MDoppler::Types rf)
    : MeasBase<MVDoppler, MDoppler::Ref>(dt, rf) {}

MDoppler::MDoppler(const Quantity &dt)
    : MeasBase<MVDoppler, MDoppler::Ref>(dt, MDoppler::DEFAULT) {}

MDoppler::MDoppler(const Quantity &dt, const MDoppler::Ref &rf)
    : MeasBase<MVDoppler, MDoppler::Ref>(dt, rf) {}

MDoppler::MDoppler(const Quantity &dt, MDoppler::Types rf)
    : MeasBase<MVDoppler, MDoppler::Ref>(dt, rf) {}

MDoppler::MDoppler(const Measure *dt) : MeasBase<MVDoppler, MDoppler::Ref>(dt) {}

MDoppler::MDoppler(const MeasValue *dt)
    : MeasBase<MVDoppler, MDoppler::Ref>(*(MVDoppler *)dt, MDoppler::DEFAULT) {}

// # Destructor
MDoppler::~MDoppler() {}

// # Operators

// # Member functions
const std::string &MDoppler::tellMe() const { return MDoppler::showMe(); }

const std::string &MDoppler::showMe() {
  static const std::string name("Doppler");
  return name;
}

void MDoppler::assure(const Measure &in) {
  if (!dynamic_cast<const MDoppler *>(&in)) {
    throw(AipsError("Illegal Measure type argument: " + MDoppler::showMe()));
  }
}

MDoppler::Types MDoppler::castType(unsigned int tp) {
  MDoppler::checkMyTypes();
  AlwaysAssert(tp < MDoppler::N_Types, AipsError);
  return static_cast<MDoppler::Types>(tp);
}

const std::string &MDoppler::showType(MDoppler::Types tp) {
  static const std::string tname[MDoppler::N_Types] = {"RADIO", "OPTICAL", "RATIO", "TRUE",
                                                       "GAMMA"};

  MDoppler::checkMyTypes();
  return tname[tp];
}

const std::string &MDoppler::showType(unsigned int tp) {
  return MDoppler::showType(MDoppler::castType(tp));
}

const std::string *MDoppler::allMyTypes(int &nall, int &nextra, const unsigned int *&typ) {
  static const int N_name = 8;
  static const int N_extra = 0;
  static const std::string tname[N_name] = {"RADIO", "Z",       "RATIO", "BETA",
                                            "GAMMA", "OPTICAL", "TRUE",  "RELATIVISTIC"};

  static const unsigned int oname[N_name] = {MDoppler::RADIO, MDoppler::Z,     MDoppler::RATIO,
                                             MDoppler::BETA,  MDoppler::GAMMA, MDoppler::Z,
                                             MDoppler::BETA,  MDoppler::BETA};

  MDoppler::checkMyTypes();
  nall = N_name;
  nextra = N_extra;
  typ = oname;
  return tname;
}

const std::string *MDoppler::allTypes(int &nall, int &nextra, const unsigned int *&typ) const {
  return MDoppler::allMyTypes(nall, nextra, typ);
}

void MDoppler::checkTypes() const { MDoppler::checkMyTypes(); }

void MDoppler::checkMyTypes() {
  // Multiple threads could execute this, but that is harmless.
  static bool first(true);
  if (first) {
    first = false;
    int nall, nex;
    const unsigned int *typ;
    const std::string *const tps = MDoppler::allMyTypes(nall, nex, typ);
    MDoppler::Types tp;
    for (int i = 0; i < nall; i++) {
      AlwaysAssert(MDoppler::getType(tp, MDoppler::showType(typ[i])) && tp == int(typ[i]) &&
                       MDoppler::getType(tp, tps[i]) && tp == int(typ[i]),
                   AipsError);
    }
    for (int i = 0; i < N_Types; i++) {
      AlwaysAssert(MDoppler::getType(tp, MDoppler::showType(i)) && tp == i, AipsError);
    }
  }
}

bool MDoppler::getType(MDoppler::Types &tp, const std::string &in) {
  const unsigned int *oname;
  int nall, nex;
  const std::string *tname = MDoppler::allMyTypes(nall, nex, oname);

  int i = Measure::giveMe(in, nall, tname);

  if (i >= nall)
    return false;
  else
    tp = static_cast<MDoppler::Types>(oname[i]);
  return true;
}

bool MDoppler::giveMe(MDoppler::Ref &mr, const std::string &in) {
  MDoppler::Types tp;
  if (MDoppler::getType(tp, in))
    mr = MDoppler::Ref(tp);
  else {
    mr = MDoppler::Ref();
    return false;
  }
  return true;
}

bool MDoppler::setOffset(const Measure &in) {
  if (!dynamic_cast<const MDoppler *>(&in)) return false;
  ref.set(in);
  return true;
}

bool MDoppler::setRefString(const std::string &in) {
  MDoppler::Types tp;
  if (MDoppler::getType(tp, in)) {
    ref.setType(tp);
    return true;
  }
  ref.setType(MDoppler::DEFAULT);
  return false;
}

const std::string &MDoppler::getDefaultType() const {
  return MDoppler::showType(MDoppler::DEFAULT);
}

std::string MDoppler::getRefString() const { return MDoppler::showType(ref.getType()); }

Quantity MDoppler::get(const Unit &un) const { return data.get(un); }

Measure *MDoppler::clone() const { return (new MDoppler(*this)); }

Vector<double> MDoppler::shiftFrequency(const Vector<double> &freq) const {
  Vector<double> tmp(freq.nelements());
  double factor = sqrt((1 - data.getValue()) / (1 + data.getValue()));
  for (unsigned int i = 0; i < freq.nelements(); ++i) tmp[i] = freq[i] * factor;
  return tmp;
}

Quantum<Vector<double>> MDoppler::shiftFrequency(const Quantum<Vector<double>> &freq) const {
  Vector<double> tmp(freq.getValue().nelements());
  tmp = freq.getValue();
  double factor = sqrt((1 - data.getValue()) / (1 + data.getValue()));
  for (unsigned int i = 0; i < tmp.nelements(); ++i) {
    tmp[i] = MVFrequency(Quantity(tmp[i], freq.getFullUnit())).getValue() * factor;
  }
  for (unsigned int i = 0; i < tmp.nelements(); ++i) {
    tmp[i] = MVFrequency(tmp[i]).get(freq.getFullUnit()).getValue();
  }
  return Quantum<Vector<double>>(tmp, freq.getFullUnit());
}

}  // namespace casacore
