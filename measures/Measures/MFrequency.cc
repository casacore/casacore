// # MFrequency.cc: A Measure: wave characteristics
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
#include <casacore/casa/Utilities/Assert.h>
#include <casacore/measures/Measures/MFrequency.h>
#include <casacore/measures/Measures/MDoppler.h>
#include <casacore/measures/Measures/MCDoppler.h>
#include <casacore/measures/Measures/MeasConvert.h>

#include <string>

namespace casacore {  // # NAMESPACE CASACORE - BEGIN

// # Constructors
MFrequency::MFrequency() : MeasBase<MVFrequency, MFrequency::Ref>() {}

MFrequency::MFrequency(const MVFrequency &dt)
    : MeasBase<MVFrequency, MFrequency::Ref>(dt, MFrequency::DEFAULT) {}

MFrequency::MFrequency(const MVFrequency &dt, const MFrequency::Ref &rf)
    : MeasBase<MVFrequency, MFrequency::Ref>(dt, rf) {}

MFrequency::MFrequency(const MVFrequency &dt, MFrequency::Types rf)
    : MeasBase<MVFrequency, MFrequency::Ref>(dt, rf) {}

MFrequency::MFrequency(const Quantity &dt)
    : MeasBase<MVFrequency, MFrequency::Ref>(dt, MFrequency::DEFAULT) {}

MFrequency::MFrequency(const Quantity &dt, const MFrequency::Ref &rf)
    : MeasBase<MVFrequency, MFrequency::Ref>(dt, rf) {}

MFrequency::MFrequency(const Quantity &dt, MFrequency::Types rf)
    : MeasBase<MVFrequency, MFrequency::Ref>(dt, rf) {}

MFrequency::MFrequency(const Measure *dt) : MeasBase<MVFrequency, MFrequency::Ref>(dt) {}

MFrequency::MFrequency(const MeasValue *dt)
    : MeasBase<MVFrequency, MFrequency::Ref>(*(MVFrequency *)dt, MFrequency::DEFAULT) {}

// # Destructor
MFrequency::~MFrequency() {}

// # Operators

// # Member functions

const std::string &MFrequency::tellMe() const { return MFrequency::showMe(); }

const std::string &MFrequency::showMe() {
  static const std::string name("Frequency");
  return name;
}

void MFrequency::assure(const Measure &in) {
  if (!dynamic_cast<const MFrequency *>(&in)) {
    throw(AipsError("Illegal Measure type argument: " + MFrequency::showMe()));
  }
}

MFrequency::Types MFrequency::castType(unsigned int tp) {
  MFrequency::checkMyTypes();

  if ((tp & MFrequency::EXTRA) == 0) {
    AlwaysAssert(tp < MFrequency::N_Types, AipsError);
  } else {
    AlwaysAssert((tp & ~MFrequency::EXTRA) < (MFrequency::N_Other - MFrequency::EXTRA), AipsError);
  }

  return static_cast<MFrequency::Types>(tp);
}

const std::string &MFrequency::showType(MFrequency::Types tp) {
  static const std::string tname[MFrequency::N_Types] = {"REST", "LSRK",    "LSRD",   "BARY", "GEO",
                                                         "TOPO", "GALACTO", "LGROUP", "CMB"};
  static const std::string ename[MFrequency::N_Other - MFrequency::EXTRA] = {"Undefined"};

  MFrequency::checkMyTypes();
  if ((tp & MFrequency::EXTRA) == 0) return tname[tp];
  return ename[tp & ~MFrequency::EXTRA];
}

const std::string &MFrequency::showType(unsigned int tp) {
  return MFrequency::showType(MFrequency::castType(tp));
}

const std::string *MFrequency::allMyTypes(int &nall, int &nextra, const unsigned int *&typ) {
  static const int N_name = 10;
  static const int N_extra = 1;
  static const std::string tname[N_name] = {"REST", "LSRK",    "LSRD",   "BARY", "GEO",
                                            "TOPO", "GALACTO", "LGROUP", "CMB",  "Undefined"};

  static const unsigned int oname[N_name] = {
      MFrequency::REST, MFrequency::LSRK,     MFrequency::LSRD,    MFrequency::BARY,
      MFrequency::GEO,  MFrequency::TOPO,     MFrequency::GALACTO, MFrequency::LGROUP,
      MFrequency::CMB,  MFrequency::Undefined};

  MFrequency::checkMyTypes();
  nall = N_name;
  nextra = N_extra;
  typ = oname;
  return tname;
}

const std::string *MFrequency::allTypes(int &nall, int &nextra, const unsigned int *&typ) const {
  return MFrequency::allMyTypes(nall, nextra, typ);
}

bool MFrequency::getType(MFrequency::Types &tp, const std::string &in) {
  const unsigned int *oname;
  int nall, nex;
  const std::string *tname = MFrequency::allMyTypes(nall, nex, oname);

  int i = Measure::giveMe(in, nall, tname);

  if (i >= nall)
    return false;
  else
    tp = static_cast<MFrequency::Types>(oname[i]);
  return true;
}

MFrequency::Types MFrequency::typeFromString(const std::string &in) {
  MFrequency::Types tp;
  ThrowIf(!getType(tp, in), in + " is not a recognized type identifier");
  return tp;
}

void MFrequency::checkTypes() const { MFrequency::checkMyTypes(); }

void MFrequency::checkMyTypes() {
  static bool first(true);
  if (first) {
    first = false;
    int nall, nex;
    const unsigned int *typ;
    const std::string *const tps = MFrequency::allMyTypes(nall, nex, typ);
    MFrequency::Types tp;
    for (int i = 0; i < nall; i++) {
      AlwaysAssert(MFrequency::getType(tp, MFrequency::showType(typ[i])) && tp == int(typ[i]) &&
                       MFrequency::getType(tp, tps[i]) && tp == int(typ[i]),
                   AipsError);
    }
    for (int i = 0; i < N_Types; i++) {
      AlwaysAssert(MFrequency::getType(tp, MFrequency::showType(i)) && tp == i, AipsError);
    }
  }
}

bool MFrequency::giveMe(MFrequency::Ref &mr, const std::string &in) {
  MFrequency::Types tp;
  if (MFrequency::getType(tp, in))
    mr = MFrequency::Ref(tp);
  else {
    mr = MFrequency::Ref();
    return false;
  }
  return true;
}

bool MFrequency::setOffset(const Measure &in) {
  if (!dynamic_cast<const MFrequency *>(&in)) return false;
  ref.set(in);
  return true;
}

bool MFrequency::setRefString(const std::string &in) {
  MFrequency::Types tp;
  if (MFrequency::getType(tp, in)) {
    ref.setType(tp);
    return true;
  }
  ref.setType(MFrequency::DEFAULT);
  return false;
}

const std::string &MFrequency::getDefaultType() const {
  return MFrequency::showType(MFrequency::DEFAULT);
}

std::string MFrequency::getRefString() const { return MFrequency::showType(ref.getType()); }

Quantity MFrequency::get(const Unit &un) const { return data.get(un); }

MDoppler MFrequency::toDoppler(const MVFrequency &rest) {
  double t = data / rest;
  t *= t;
  return MDoppler(MVDoppler((1 - t) / (1 + t)), MDoppler::BETA);
}

MDoppler MFrequency::toDoppler(const MVFrequency &rest) const {
  double t = data / rest;
  t *= t;
  return MDoppler(MVDoppler((1 - t) / (1 + t)), MDoppler::BETA);
}

MDoppler MFrequency::toDoppler(const Measure &in, const MVFrequency &rest) {
  MFrequency::assure(in);
  double t = ((MVFrequency *)(in.getData()))->getValue() / rest.getValue();
  t *= t;
  return MDoppler(MVDoppler((1 - t) / (1 + t)), MDoppler::BETA);
}

MFrequency MFrequency::fromDoppler(const MDoppler &dop, const MVFrequency &rest) {
  return MFrequency::fromDoppler(dop, rest, MFrequency::LSRK);
}

MFrequency MFrequency::fromDoppler(const MDoppler &dop, const MVFrequency &rest,
                                   MFrequency::Types type) {
  double t = MDoppler::Convert(dop, MDoppler::BETA)().getValue();
  t = (1 - t) / (1 + t);
  return MFrequency(MVFrequency(sqrt(t) * rest.getValue()), type);
}

MFrequency MFrequency::fromDoppler(const Measure &dop, const MVFrequency &rest,
                                   MFrequency::Types type) {
  MDoppler::assure(dop);
  double t = MDoppler::Convert(dop, MDoppler::BETA)().getValue();
  t = (1 - t) / (1 + t);
  return MFrequency(MVFrequency(sqrt(t) * rest.getValue()), type);
}

MFrequency MFrequency::toRest(const MDoppler &dop) const {
  double t = MDoppler::Convert(dop, MDoppler::BETA)().getValue();
  t = (1 - t) / (1 + t);
  return MFrequency(MVFrequency(data.getValue() / sqrt(t)), MFrequency::REST);
}

MFrequency MFrequency::toRest(const Measure &in, const Measure &dop) {
  MDoppler::assure(dop);
  MFrequency::assure(in);
  double t = MDoppler::Convert(dop, MDoppler::BETA)().getValue();
  t = (1 - t) / (1 + t);
  return MFrequency(MVFrequency(((MVFrequency *)(in.getData()))->getValue() / sqrt(t)),
                    MFrequency::REST);
}

Measure *MFrequency::clone() const { return (new MFrequency(*this)); }

}  // namespace casacore
