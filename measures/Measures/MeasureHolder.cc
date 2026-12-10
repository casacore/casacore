// # MeasureHolder.cc: A holder for Measures to enable record conversions
// # Copyright (C) 1998,1999,2000,2001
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
#include <casacore/measures/Measures/MeasureHolder.h>
#include <casacore/casa/Quanta/QuantumHolder.h>
#include <casacore/casa/Exceptions.h>
#include <casacore/casa/Quanta/Quantum.h>
#include <casacore/casa/Quanta/MeasValue.h>
#include <casacore/measures/Measures/MDirection.h>
#include <casacore/measures/Measures/MDoppler.h>
#include <casacore/measures/Measures/MEpoch.h>
#include <casacore/measures/Measures/MFrequency.h>
#include <casacore/measures/Measures/MPosition.h>
#include <casacore/measures/Measures/MRadialVelocity.h>
#include <casacore/measures/Measures/MBaseline.h>
#include <casacore/measures/Measures/Muvw.h>
#include <casacore/measures/Measures/MEarthMagnetic.h>
#include <casacore/casa/Containers/RecordInterface.h>
#include <casacore/casa/Containers/RecordFieldId.h>
#include <casacore/casa/Containers/Record.h>
#include <casacore/casa/Arrays/Vector.h>
#include <casacore/casa/IO/ArrayIO.h>
#include <casacore/casa/BasicSL/String.h>
#include <casacore/casa/Logging/LogIO.h>
#include <casacore/casa/Logging/LogOrigin.h>

#include <string>

namespace casacore {  // # NAMESPACE CASACORE - BEGIN

// # Constructors
MeasureHolder::MeasureHolder() : mvhold_p(0), convertmv_p(false) { createMV(0); }

MeasureHolder::MeasureHolder(const Measure &in)
    : hold_p(in.clone()), mvhold_p(0), convertmv_p(false) {}

MeasureHolder::MeasureHolder(const MeasureHolder &other)
    : RecordTransformable(), mvhold_p(0), convertmv_p(false) {
  if (other.hold_p) hold_p.reset(other.hold_p->clone());
  createMV(other.mvhold_p.nelements());
  for (unsigned int i = 0; i < mvhold_p.nelements(); i++) {
    mvhold_p[i] = other.mvhold_p[i]->clone();
  }
}

// # Destructor
MeasureHolder::~MeasureHolder() { createMV(0); }

// # Operators
MeasureHolder &MeasureHolder::operator=(const MeasureHolder &other) {
  if (this != &other) {
    if (other.hold_p) {
      hold_p.reset(other.hold_p->clone());
    } else {
      hold_p.reset();
    }
    createMV(other.mvhold_p.nelements());
    for (unsigned int i = 0; i < mvhold_p.nelements(); i++) {
      mvhold_p[i] = other.mvhold_p[i]->clone();
    }
  }
  return *this;
}

// # Member Functions
bool MeasureHolder::isEmpty() const { return (!hold_p); }

bool MeasureHolder::isMeasure() const { return static_cast<bool>(hold_p); }

bool MeasureHolder::isMDirection() const {
  return (hold_p && dynamic_cast<const MDirection *>(hold_p.get()));
}

bool MeasureHolder::isMDoppler() const {
  return (hold_p && dynamic_cast<const MDoppler *>(hold_p.get()));
}

bool MeasureHolder::isMEpoch() const {
  return (hold_p && dynamic_cast<const MEpoch *>(hold_p.get()));
}

bool MeasureHolder::isMFrequency() const {
  return (hold_p && dynamic_cast<const MFrequency *>(hold_p.get()));
}

bool MeasureHolder::isMPosition() const {
  return (hold_p && dynamic_cast<const MPosition *>(hold_p.get()));
}

bool MeasureHolder::isMRadialVelocity() const {
  return (hold_p && dynamic_cast<const MRadialVelocity *>(hold_p.get()));
}

bool MeasureHolder::isMBaseline() const {
  return (hold_p && dynamic_cast<const MBaseline *>(hold_p.get()));
}

bool MeasureHolder::isMuvw() const { return (hold_p && dynamic_cast<const Muvw *>(hold_p.get())); }

bool MeasureHolder::isMEarthMagnetic() const {
  return (hold_p && dynamic_cast<const MEarthMagnetic *>(hold_p.get()));
}

const Measure &MeasureHolder::asMeasure() const {
  if (!hold_p) {
    throw(AipsError("Empty MeasureHolder argument for asMeasure"));
  }
  return *hold_p;
}

const MDirection &MeasureHolder::asMDirection() const {
  if (!hold_p || !isMDirection()) {
    throw(AipsError("Empty or wrong MeasureHolder for asMDirection"));
  }
  return dynamic_cast<const MDirection &>(*hold_p.get());
}

const MDoppler &MeasureHolder::asMDoppler() const {
  if (!hold_p || !isMDoppler()) {
    throw(AipsError("Empty or wrong MeasureHolder for asMDoppler"));
  }
  return dynamic_cast<const MDoppler &>(*hold_p.get());
}

const MEpoch &MeasureHolder::asMEpoch() const {
  if (!hold_p || !isMEpoch()) {
    throw(AipsError("Empty or wrong MeasureHolder for asMEpoch"));
  }
  return dynamic_cast<const MEpoch &>(*hold_p.get());
}

const MFrequency &MeasureHolder::asMFrequency() const {
  if (!hold_p || !isMFrequency()) {
    throw(AipsError("Empty or wrong MeasureHolder for asMFrequency"));
  }
  return dynamic_cast<const MFrequency &>(*hold_p.get());
}

const MPosition &MeasureHolder::asMPosition() const {
  if (!hold_p || !isMPosition()) {
    throw(AipsError("Empty or wrong MeasureHolder for asMPosition"));
  }
  return dynamic_cast<const MPosition &>(*hold_p.get());
}

const MRadialVelocity &MeasureHolder::asMRadialVelocity() const {
  if (!hold_p || !isMRadialVelocity()) {
    throw(AipsError("Empty or wrong MeasureHolder for asMRadialVelocity"));
  }
  return dynamic_cast<const MRadialVelocity &>(*hold_p.get());
}

const MEarthMagnetic &MeasureHolder::asMEarthMagnetic() const {
  if (!hold_p || !isMEarthMagnetic()) {
    throw(AipsError("Empty or wrong MeasureHolder for asMEarthMagnetic"));
  }
  return dynamic_cast<const MEarthMagnetic &>(*hold_p.get());
}

const MBaseline &MeasureHolder::asMBaseline() const {
  if (!hold_p || !isMBaseline()) {
    throw(AipsError("Empty or wrong MeasureHolder for asMBaseline"));
  }
  return dynamic_cast<const MBaseline &>(*hold_p.get());
}

const Muvw &MeasureHolder::asMuvw() const {
  if (!hold_p || !isMuvw()) {
    throw(AipsError("Empty or wrong MeasureHolder for asMuvw"));
  }
  return dynamic_cast<const Muvw &>(*hold_p.get());
}

bool MeasureHolder::fromRecord(std::string &error, const RecordInterface &in) {
  if (in.isDefined(std::string("type")) && in.isDefined(std::string("refer")) &&
      in.type(in.idToNumber(RecordFieldId("type"))) == TpString &&
      in.type(in.idToNumber(RecordFieldId("refer"))) == TpString) {
    if (!getType(error, in)) {
      error += std::string("Unknown Measure record in MeasureHolder::fromRecord\n");
      return false;
    }
    std::string rf;
    in.get(RecordFieldId("refer"), rf);
    if (!hold_p->setRefString(rf)) {
      if (!rf.empty()) {
        LogIO os(
            LogOrigin("MeasureHolder", std::string("fromRecord(String, const RecordInterface"), WHERE));
        os << LogIO::WARN
           << std::string("Illegal or unknown reference type '") + rf + "' for " +
                  downcase(std::string(hold_p->tellMe())) + " definition. DEFAULT (" +
                  hold_p->getDefaultType() + ") assumed."
           << LogIO::POST;
      }
    }
    if (in.isDefined(std::string("offset")) &&
        in.type(in.idToNumber(RecordFieldId("offset"))) == TpRecord) {
      MeasureHolder x;
      if (!x.fromRecord(error, in.asRecord(RecordFieldId("offset")))) {
        return false;
      }
      if (!hold_p->setOffset(x.asMeasure())) {
        error += std::string("Unmatched offset type in MeasureHolder::fromRecord\n");
        return false;
      }
    }
    QuantumHolder q0, q1, q2;
    unsigned int n(0);
    if (in.isDefined(std::string("m0")) && in.type(in.idToNumber(RecordFieldId("m0"))) == TpRecord) {
      if (!q0.fromRecord(error, in.asRecord(RecordFieldId("m0")))) {
        return false;
      }
      n = 1;
      if (in.isDefined(std::string("m1")) && in.type(in.idToNumber(RecordFieldId("m1"))) == TpRecord) {
        if (!q1.fromRecord(error, in.asRecord(RecordFieldId("m1")))) {
          return false;
        }
        n = 2;
        if (in.isDefined(std::string("m2")) && in.type(in.idToNumber(RecordFieldId("m2"))) == TpRecord) {
          if (!q2.fromRecord(error, in.asRecord(RecordFieldId("m2")))) {
            return false;
          }
          n = 3;
        }
      }
    }
    Vector<Quantity> vq(n);
    if (n > 0)
      vq(0) = Quantity(q0.asQuantumVectorDouble().getValue()(0),
                       q0.asQuantumVectorDouble().getFullUnit());
    if (n > 1)
      vq(1) = Quantity(q1.asQuantumVectorDouble().getValue()(0),
                       q1.asQuantumVectorDouble().getFullUnit());
    if (n > 2)
      vq(2) = Quantity(q2.asQuantumVectorDouble().getValue()(0),
                       q2.asQuantumVectorDouble().getFullUnit());
    if (!hold_p->putValue(vq)) {
      error += std::string("Illegal quantity in MeasureHolder::fromRecord\n");
      return false;
    }
    unsigned int nel(0);
    if (n > 0) nel = q0.asQuantumVectorDouble().getValue().nelements();
    if (n > 1 && nel != q1.asQuantumVectorDouble().getValue().nelements()) {
      error += std::string("Illegal number of values in MeasureHolder m1\n");
      return false;
    }
    if (n > 2 && nel != q2.asQuantumVectorDouble().getValue().nelements()) {
      error += std::string("Illegal number of values in MeasureHolder m2\n");
      return false;
    }
    if (nel > 1) {
      makeMV(nel);
      for (unsigned int i = nel - 1; i < nel; i--) {
        if (n > 0)
          vq(0) = Quantity(q0.asQuantumVectorDouble().getValue()(i),
                           q0.asQuantumVectorDouble().getFullUnit());
        if (n > 1)
          vq(1) = Quantity(q1.asQuantumVectorDouble().getValue()(i),
                           q1.asQuantumVectorDouble().getFullUnit());
        if (n > 2)
          vq(2) = Quantity(q2.asQuantumVectorDouble().getValue()(i),
                           q2.asQuantumVectorDouble().getFullUnit());
        if (!hold_p->putValue(vq)) {
          error += std::string("Illegal quantity in MeasureHolder value\n");
          return false;
        }
        if (!setMV(i, *hold_p->getData())) {
          error += std::string("Illegal MeasValue in MeasureHolder value\n");
          return false;
        }
      }
    }
    convertmv_p = false;
    return true;
  }
  error += std::string("Illegal Measure record in MeasureHolder::fromRecord\n");
  return false;
}

bool MeasureHolder::fromString(std::string &error, const std::string &in) {
  if (!getType(error, in)) {
    error += std::string("Unknown Measure type in MeasureHolder::fromString\n");
    return false;
  }
  return true;
}

bool MeasureHolder::toRecord(std::string &error, RecordInterface &out) const {
  if (hold_p && putType(error, out)) {
    out.define(RecordFieldId("refer"), hold_p->getRefString());
    const Measure *off = hold_p->getRefPtr()->offset();
    if (off) {
      Record offs;
      if (!MeasureHolder(*off).toRecord(error, offs)) return false;
      out.defineRecord(RecordFieldId("offset"), offs);
    }
    // Make sure units available
    Vector<Quantum<double>> res = hold_p->getData()->getRecordValue();
    unsigned int n(res.nelements());
    unsigned int nel(nelements());
    Record val;
    // Single value only
    if (!convertmv_p || nel == 0) {
      if (n > 2) {
        if (!QuantumHolder(res(2)).toRecord(error, val)) return false;
        out.defineRecord(RecordFieldId("m2"), val);
      }
      if (n > 1) {
        if (!QuantumHolder(res(1)).toRecord(error, val)) return false;
        out.defineRecord(RecordFieldId("m1"), val);
      }
      if (n > 0) {
        if (!QuantumHolder(res(0)).toRecord(error, val)) return false;
        out.defineRecord(RecordFieldId("m0"), val);
      }
    } else {  // multiple values
      Vector<double> m2(nel);
      Vector<double> m1(nel);
      Vector<double> m0(nel);
      for (unsigned int i = 0; i < nelements(); i++) {
        if (!mvhold_p[i]) {
          error += std::string("No value specified in MeasureHolder::toRecord\n");
          return false;
        }
        res = mvhold_p[i]->getRecordValue();
        if (n > 2) m2(i) = res(2).getValue();
        if (n > 1) m1(i) = res(1).getValue();
        if (n > 0) m0(i) = res(0).getValue();
      }
      if (n > 2) {
        if (!QuantumHolder(Quantum<Vector<double>>(m2, res(2).getFullUnit())).toRecord(error, val))
          return false;
        out.defineRecord(RecordFieldId("m2"), val);
      }
      if (n > 1) {
        if (!QuantumHolder(Quantum<Vector<double>>(m1, res(1).getFullUnit())).toRecord(error, val))
          return false;
        out.defineRecord(RecordFieldId("m1"), val);
      }
      if (n > 0) {
        if (!QuantumHolder(Quantum<Vector<double>>(m0, res(0).getFullUnit())).toRecord(error, val))
          return false;
        out.defineRecord(RecordFieldId("m0"), val);
      }
    }
    return true;
  }
  error += std::string("No Measure specified in MeasureHolder::toRecord\n");
  return false;
}

void MeasureHolder::toRecord(RecordInterface &out) const {
  std::string error;
  if (!toRecord(error, out)) {
    throw AipsError(error);
  }
}

bool MeasureHolder::toType(std::string &error, RecordInterface &out) const {
  if (hold_p && putType(error, out)) return true;
  error += std::string("No Measure specified in MeasureHolder::toType\n");
  return false;
}

bool MeasureHolder::fromType(std::string &error, const RecordInterface &in) {
  if (in.isDefined(std::string("type")) && in.type(in.idToNumber(RecordFieldId("type"))) == TpString) {
    if (!getType(error, in)) {
      error += std::string("Unknown Measure record in MeasureHolder::fromType\n");
      return false;
    }
    return true;
  }
  error += std::string("Illegal Measure record in MeasureHolder::fromType\n");
  return false;
}

const std::string &MeasureHolder::ident() const {
  static std::string myid = "meas";
  return myid;
}

bool MeasureHolder::setMV(unsigned int pos, const MeasValue &in) {
  if (mvhold_p.nelements() > pos)
    mvhold_p[pos] = in.clone();
  else
    return false;
  convertmv_p = true;
  return true;
}

MeasValue *MeasureHolder::getMV(unsigned int pos) const {
  if (mvhold_p.nelements() > pos)
    return mvhold_p[pos];
  else
    return static_cast<MeasValue *>(nullptr);
}

bool MeasureHolder::putType(std::string &, RecordInterface &out) const {
  out.define(RecordFieldId("type"), downcase(std::string(hold_p->tellMe())));
  return true;
}

bool MeasureHolder::getType(std::string &error, const RecordInterface &in) {
  std::string tp;
  in.get(RecordFieldId("type"), tp);
  return getType(error, tp);
}

bool MeasureHolder::getType(std::string &error, const std::string &in) {
  std::string tp(in);
  ToLowerCaseInPlace(tp);
  hold_p.reset();
  if (tp == downcase(MDirection::showMe())) {
    hold_p.reset(new MDirection());
  } else if (tp == downcase(MDoppler::showMe())) {
    hold_p.reset(new MDoppler());
  } else if (tp == downcase(MEpoch::showMe())) {
    hold_p.reset(new MEpoch());
  } else if (tp == downcase(MFrequency::showMe())) {
    hold_p.reset(new MFrequency());
  } else if (tp == downcase(MPosition::showMe())) {
    hold_p.reset(new MPosition());
  } else if (tp == downcase(MRadialVelocity::showMe())) {
    hold_p.reset(new MRadialVelocity());
  } else if (tp == downcase(MBaseline::showMe())) {
    hold_p.reset(new MBaseline());
  } else if (tp == downcase(Muvw::showMe())) {
    hold_p.reset(new Muvw());
  } else if (tp == downcase(MEarthMagnetic::showMe())) {
    hold_p.reset(new MEarthMagnetic());
  } else {
    error = in + " is an unknown measure type";
    return false;
  }
  return true;
}

void MeasureHolder::createMV(unsigned int n) {
  for (unsigned int i = 0; i < mvhold_p.nelements(); i++) {
    delete mvhold_p[i];
    mvhold_p[i] = nullptr;
  }
  mvhold_p.resize(n);
  for (unsigned int i = 0; i < mvhold_p.nelements(); i++) mvhold_p[i] = nullptr;
}

}  // namespace casacore
