// # LCSlicer.cc: Class to define a rectangular box of interest with strides
// # Copyright (C) 1998,1999,2000,2001,2002,2003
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

#include <casacore/lattices/LRegions/LCSlicer.h>
#include <casacore/casa/Arrays/Slicer.h>
#include <casacore/casa/Arrays/IPosition.h>
#include <casacore/tables/Tables/TableRecord.h>
#include <casacore/casa/Arrays/Vector.h>
#include <casacore/casa/BasicMath/Math.h>
#include <casacore/casa/Exceptions/Error.h>
#include <casacore/casa/iostream.h>
#include <casacore/casa/sstream.h>

#include <string>

namespace casacore {  // # NAMESPACE CASACORE - BEGIN

LCSlicer::LCSlicer()
    : itsIsFractional(false), itsIsAbsolute(false), itsIsUnspecified(true), itsIsStrided(false) {}

LCSlicer::LCSlicer(const Vector<float>& blc, const Vector<float>& trc, bool fractional,
                   RegionType::AbsRelType absRel)
    : itsBlc(blc.copy()), itsTrc(trc.copy()), itsInc(blc.size()) {
  itsInc = 1;
  fillFlags(fractional, absRel, blc.size(), trc.size(), itsInc.size());
  fill();
}

LCSlicer::LCSlicer(const Vector<float>& blc, const Vector<float>& trc, const Vector<float>& inc,
                   bool fractional, RegionType::AbsRelType absRel)
    : itsBlc(blc.copy()), itsTrc(trc.copy()), itsInc(inc.copy()) {
  fillFlags(fractional, absRel, blc.size(), trc.size(), inc.size());
  fill();
}

LCSlicer::LCSlicer(const Vector<float>& blc, const Vector<float>& trc, const Vector<float>& inc,
                   const Vector<bool>& fractionalBlc, const Vector<bool>& fractionalTrc,
                   const Vector<bool>& fractionalInc, const Vector<int>& absRelBlc,
                   const Vector<int>& absRelTrc)
    : itsBlc(blc.copy()),
      itsTrc(trc.copy()),
      itsInc(inc.copy()),
      itsFracBlc(fractionalBlc.copy()),
      itsFracTrc(fractionalTrc.copy()),
      itsFracInc(fractionalInc.copy()),
      itsAbsRelBlc(absRelBlc.copy()),
      itsAbsRelTrc(absRelTrc.copy()) {
  fill();
}

LCSlicer::LCSlicer(const Vector<double>& blc, const Vector<double>& trc, bool fractional,
                   RegionType::AbsRelType absRel) {
  Vector<double> inc(blc.size());
  inc = 1;
  fillFlags(fractional, absRel, blc.size(), trc.size(), inc.size());
  fillFromDouble(blc, trc, inc);
}

LCSlicer::LCSlicer(const Vector<double>& blc, const Vector<double>& trc, const Vector<double>& inc,
                   bool fractional, RegionType::AbsRelType absRel) {
  fillFlags(fractional, absRel, blc.size(), trc.size(), inc.size());
  fillFromDouble(blc, trc, inc);
}

LCSlicer::LCSlicer(const Vector<double>& blc, const Vector<double>& trc, const Vector<double>& inc,
                   const Vector<bool>& fractionalBlc, const Vector<bool>& fractionalTrc,
                   const Vector<bool>& fractionalInc, const Vector<int>& absRelBlc,
                   const Vector<int>& absRelTrc)
    : itsFracBlc(fractionalBlc.copy()),
      itsFracTrc(fractionalTrc.copy()),
      itsFracInc(fractionalInc.copy()),
      itsAbsRelBlc(absRelBlc.copy()),
      itsAbsRelTrc(absRelTrc.copy()) {
  fillFromDouble(blc, trc, inc);
}

LCSlicer::LCSlicer(const Slicer& slicer) {
  unsigned int ndim = slicer.ndim();
  fillFlags(false, false, ndim, ndim, ndim);
  fillFromIPosition(slicer.start(), slicer.end(), slicer.stride());
}

LCSlicer::LCSlicer(const IPosition& blc, const IPosition& trc, RegionType::AbsRelType absRel) {
  IPosition inc(blc.size());
  inc = 1;
  fillFlags(false, absRel, blc.size(), trc.size(), inc.size());
  fillFromIPosition(blc, trc, inc);
}

LCSlicer::LCSlicer(const IPosition& blc, const IPosition& trc, const IPosition& inc,
                   RegionType::AbsRelType absRel) {
  fillFlags(false, absRel, blc.size(), trc.size(), inc.size());
  fillFromIPosition(blc, trc, inc);
}

LCSlicer::LCSlicer(const IPosition& blc, const IPosition& trc, const IPosition& inc,
                   const Vector<int>& absRelBlc, const Vector<int>& absRelTrc)
    : itsFracBlc(blc.size()),
      itsFracTrc(trc.size()),
      itsFracInc(inc.size()),
      itsAbsRelBlc(absRelBlc.copy()),
      itsAbsRelTrc(absRelTrc.copy()) {
  itsFracBlc = false;
  itsFracTrc = false;
  itsFracInc = false;
  fillFromIPosition(blc, trc, inc);
}

LCSlicer::LCSlicer(const LCSlicer& other)
    : itsBlc(other.itsBlc),
      itsTrc(other.itsTrc),
      itsInc(other.itsInc),
      itsFracBlc(other.itsFracBlc),
      itsFracTrc(other.itsFracTrc),
      itsFracInc(other.itsFracInc),
      itsAbsRelBlc(other.itsAbsRelBlc),
      itsAbsRelTrc(other.itsAbsRelTrc),
      itsIsFractional(other.itsIsFractional),
      itsIsAbsolute(other.itsIsAbsolute),
      itsIsUnspecified(other.itsIsUnspecified),
      itsIsStrided(other.itsIsStrided),
      itsComment(other.itsComment) {}

LCSlicer::~LCSlicer() {}

LCSlicer& LCSlicer::operator=(const LCSlicer& other) {
  if (this != &other) {
    unsigned int nr = other.itsBlc.size();
    itsBlc.resize(nr);
    itsTrc.resize(nr);
    itsInc.resize(nr);
    itsBlc = other.itsBlc;
    itsTrc = other.itsTrc;
    itsInc = other.itsInc;
    itsFracBlc.resize(nr);
    itsFracTrc.resize(nr);
    itsFracInc.resize(nr);
    itsAbsRelBlc.resize(nr);
    itsAbsRelTrc.resize(nr);
    itsFracBlc = other.itsFracBlc;
    itsFracTrc = other.itsFracTrc;
    itsFracInc = other.itsFracInc;
    itsAbsRelBlc = other.itsAbsRelBlc;
    itsAbsRelTrc = other.itsAbsRelTrc;
    itsIsFractional = other.itsIsFractional;
    itsIsAbsolute = other.itsIsAbsolute;
    itsIsUnspecified = other.itsIsUnspecified;
    itsIsStrided = other.itsIsStrided;
    itsComment = other.itsComment;
  }
  return *this;
}

bool LCSlicer::operator==(const LCSlicer& other) const {
  // Compare private data.
  if (itsBlc.size() != other.itsBlc.size() || itsIsFractional != other.itsIsFractional ||
      itsIsAbsolute != other.itsIsAbsolute || itsIsUnspecified != other.itsIsUnspecified ||
      itsIsStrided != other.itsIsStrided) {
    return false;
  }
  for (unsigned int i = 0; i < itsInc.size(); i++) {
    if (!near(itsBlc[i], other.itsBlc[i]) || !near(itsTrc[i], other.itsTrc[i]) ||
        !near(itsInc[i], other.itsInc[i])) {
      return false;
    }
    if (itsFracBlc[i] != other.itsFracBlc[i] || itsFracTrc[i] != other.itsFracTrc[i] ||
        itsFracInc[i] != other.itsFracInc[i] || itsAbsRelBlc[i] != other.itsAbsRelBlc[i] ||
        itsAbsRelTrc[i] != other.itsAbsRelTrc[i]) {
      return false;
    }
  }
  return true;
}

void LCSlicer::fillFlags(bool fractional, int absRel, unsigned int nrblc, unsigned int nrtrc,
                         unsigned int nrinc) {
  itsFracBlc.resize(nrblc);
  itsFracTrc.resize(nrtrc);
  itsFracInc.resize(nrinc);
  itsAbsRelBlc.resize(nrblc);
  itsAbsRelTrc.resize(nrtrc);
  itsFracBlc = fractional;
  itsFracTrc = fractional;
  itsFracInc = false;
  itsAbsRelBlc = absRel;
  itsAbsRelTrc = absRel;
}

void LCSlicer::fillFromDouble(const Vector<double>& blc, const Vector<double>& trc,
                              const Vector<double>& inc) {
  unsigned int i;
  itsBlc.resize(blc.size());
  for (i = 0; i < blc.size(); i++) {
    itsBlc[i] = blc[i];
  }
  itsTrc.resize(trc.size());
  for (i = 0; i < trc.size(); i++) {
    itsTrc[i] = trc[i];
  }
  itsInc.resize(inc.size());
  for (i = 0; i < inc.size(); i++) {
    itsInc[i] = inc[i];
  }
  fill();
}

void LCSlicer::fillFromIPosition(const IPosition& blc, const IPosition& trc, const IPosition& inc) {
  unsigned int i;
  itsBlc.resize(blc.size());
  for (i = 0; i < blc.size(); i++) {
    itsBlc[i] = blc[i];
  }
  itsTrc.resize(trc.size());
  for (i = 0; i < trc.size(); i++) {
    itsTrc[i] = trc[i];
  }
  itsInc.resize(inc.size());
  for (i = 0; i < inc.size(); i++) {
    itsInc[i] = inc[i];
  }
  fill();
}

void LCSlicer::fill() {
  // Check if the corresponding vectors have equal lengths.
  unsigned int nrblc = itsBlc.size();
  unsigned int nrtrc = itsTrc.size();
  unsigned int nrinc = itsInc.size();
  if (itsFracBlc.size() != nrblc || itsAbsRelBlc.size() != nrblc) {
    throw(
        AipsError("LCSlicer::LCSLicer - "
                  "blc, fracBlc, and absRelBlc have unequal lengths"));
  }
  if (itsFracTrc.size() != nrtrc || itsAbsRelTrc.size() != nrtrc) {
    throw(
        AipsError("LCSlicer::LCSLicer - "
                  "trc, fracTrc, and absRelTrc have unequal lengths"));
  }
  if (itsFracInc.size() != nrinc) {
    throw(
        AipsError("LCSlicer::LCSLicer - "
                  "inc and fracInc have unequal lengths"));
  }
  // Give all vectors the same length.
  // Pad with default values.
  unsigned int nr = max(max(nrblc, nrtrc), nrinc);
  if (nrblc < nr) {
    itsBlc.resize(nr, true);
    itsFracBlc.resize(nr, true);
    itsAbsRelBlc.resize(nr, true);
    for (unsigned int i = nrblc; i < nr; i++) {
      itsBlc[i] = Slicer::MimicSource;
      itsFracBlc[i] = false;
      itsAbsRelBlc[i] = RegionType::Abs;
    }
  }
  if (nrtrc < nr) {
    itsTrc.resize(nr, true);
    itsFracTrc.resize(nr, true);
    itsAbsRelTrc.resize(nr, true);
    for (unsigned int i = nrtrc; i < nr; i++) {
      itsTrc[i] = Slicer::MimicSource;
      itsFracTrc[i] = false;
      itsAbsRelTrc[i] = RegionType::Abs;
    }
  }
  if (nrinc < nr) {
    itsInc.resize(nr, true);
    itsFracInc.resize(nr, true);
    for (unsigned int i = nrinc; i < nr; i++) {
      itsInc[i] = 1;
      itsFracInc[i] = false;
    }
  }
  // Check if the region is absloute, fractional, unspecified, or strided.
  // The float representation of MimicSource (-2147483646) is inaccurate in the
  // last digits, so be relaxed in testing it. Use a margin of 10.
  itsIsFractional = false;
  itsIsAbsolute = true;
  itsIsUnspecified = false;
  itsIsStrided = false;
  for (unsigned int i = 0; i < nr; i++) {
    if (static_cast<int64_t>(itsBlc[i]) < Slicer::MimicSource + 10) {
      itsIsUnspecified = true;
      itsFracBlc[i] = false;
      itsAbsRelBlc[i] = RegionType::Abs;
    }
    if (static_cast<int64_t>(itsTrc[i]) < Slicer::MimicSource + 10) {
      itsIsUnspecified = true;
      itsFracTrc[i] = false;
      itsAbsRelTrc[i] = RegionType::Abs;
    }
    if (itsFracBlc[i] || itsFracTrc[i] || itsFracInc[i]) {
      itsIsFractional = true;
    }
    if (itsAbsRelBlc != RegionType::Abs || itsAbsRelTrc != RegionType::Abs) {
      itsIsAbsolute = false;
    }
    if (itsInc[i] != 1 || itsFracInc[i]) {
      itsIsStrided = true;
    }
  }
}

Slicer LCSlicer::toSlicer(const IPosition& referencePixel, const IPosition& newLatticeShape) const {
  unsigned int nr = referencePixel.size();
  Vector<float> vec(nr);
  for (unsigned int i = 0; i < nr; i++) {
    vec[i] = referencePixel[i];
  }
  return toSlicer(vec, newLatticeShape);
}
Slicer LCSlicer::toSlicer(const Vector<double>& referencePixel,
                          const IPosition& newLatticeShape) const {
  unsigned int nr = referencePixel.size();
  Vector<float> vec(nr);
  for (unsigned int i = 0; i < nr; i++) {
    vec[i] = referencePixel[i];
  }
  return toSlicer(vec, newLatticeShape);
}
Slicer LCSlicer::toSlicer(const Vector<float>& referencePixel,
                          const IPosition& newLatticeShape) const {
  unsigned int i;
  if (referencePixel.size() != newLatticeShape.size()) {
    throw(
        AipsError("LCSlicer::makeComplete - "
                  "referencePixel and newLatticeShape vectors "
                  "do not have same length"));
  }
  unsigned int ndreg = ndim();
  unsigned int ndout = newLatticeShape.size();
  if (ndout < ndreg) {
    throw(
        AipsError("LCSlicer::makeComplete - "
                  "length of newLatticeShape vector less than "
                  "dimensionality of region"));
  }
  // The output result can have a higher dimensionality than the region
  // (resulting in auto-extension).
  // So create the results with default values which are suitable
  // for axes to be added.
  IPosition blc(ndout, 0);
  IPosition trc(newLatticeShape - 1);
  IPosition inc(ndout, 1);
  // Now convert the region's blc,trc,inc to a normal blc,trc,inc.
  // The float representation of MimicSource (-2147483646) is inaccurate in the
  // last digits, so be relaxed in testing it. Use a margin of 10.
  for (i = 0; i < ndreg; i++) {
    float v = itsBlc[i];
    if (static_cast<int64_t>(v) < Slicer::MimicSource + 10) {
      v = 0;
    } else {
      if (itsFracBlc[i]) {
        v *= newLatticeShape[i];
      }
      if (itsAbsRelBlc[i] == RegionType::RelRef) {
        v += referencePixel[i];
      } else if (itsAbsRelBlc[i] == RegionType::RelCen) {
        v += float(newLatticeShape[i]) / 2;
      }
    }
    blc[i] = int(v + 0.5);
    v = itsTrc[i];
    if (static_cast<int64_t>(v) < Slicer::MimicSource + 10) {
      v = newLatticeShape[i] - 1;
    } else {
      if (itsFracTrc[i]) {
        v *= newLatticeShape[i];
        v -= 1;
      }
      if (itsAbsRelTrc[i] == RegionType::RelRef) {
        v += referencePixel[i];
      } else if (itsAbsRelTrc[i] == RegionType::RelCen) {
        v += float(newLatticeShape[i]) / 2;
      }
    }
    trc[i] = int(v + 0.5);
    v = itsInc[i];
    if (static_cast<int64_t>(v) < Slicer::MimicSource + 10) {
      v = 1;
    } else {
      if (itsFracInc[i]) {
        v *= newLatticeShape[i];
      }
    }
    inc[i] = int(v + 0.5);
  }
  for (i = 0; i < ndout; i++) {
    // Make sure box does not exceed lattice.
    if (blc[i] < 0) {
      blc[i] = 0;
    }
    if (trc[i] >= newLatticeShape[i]) {
      trc[i] = newLatticeShape[i] - 1;
    }
    if (blc[i] > trc[i]) {
      ostringstream bstr, tstr;
      bstr << blc;
      tstr << trc;
      throw(
          AipsError("LCSlicer::toSlicer - "
                    "blc " +
                    bstr.str() + " must be <= trc " + tstr.str()));
    }
  }
  // Return the completed LCSlicer as a Slicer.
  return Slicer(blc, trc, inc, Slicer::endIsLast);
}

bool LCSlicer::isComplete() const {
  return (!itsIsFractional && itsIsAbsolute && !itsIsUnspecified);
}

std::string LCSlicer::className() { return "LCSlicer"; }

std::string LCSlicer::type() const { return className(); }

TableRecord LCSlicer::toRecord(const std::string&) const {
  TableRecord rec;
  rec.define("isRegion", int(RegionType::ArrSlicer));
  rec.define("name", className());
  rec.define("comment", itsComment);
  // Write 1-relative.
  rec.define("oneRel", true);
  Vector<float> blc(itsBlc.copy());
  Vector<float> trc(itsTrc.copy());
  for (unsigned int i = 0; i < itsBlc.size(); i++) {
    if (!itsFracBlc[i] && itsAbsRelBlc[i] == RegionType::Abs) {
      blc[i]++;
    }
    if (!itsFracTrc[i] && itsAbsRelTrc[i] == RegionType::Abs) {
      trc[i]++;
    }
  }
  rec.define("blc", blc);
  rec.define("trc", trc);
  rec.define("inc", itsInc);
  rec.define("fracblc", itsFracBlc);
  rec.define("fractrc", itsFracTrc);
  rec.define("fracinc", itsFracInc);
  rec.define("arblc", itsAbsRelBlc);
  rec.define("artrc", itsAbsRelTrc);
  return rec;
}

LCSlicer* LCSlicer::fromRecord(const TableRecord& rec, const std::string&) {
  unsigned int i;
  if (!rec.isDefined("isRegion") || rec.asInt("isRegion") != RegionType::ArrSlicer) {
    throw(
        AipsError("LCSlicer::fromRecord - "
                  "record does not contain an LCSlicer"));
  }
  // If 1-relative, subtract 1 from blc and trc.
  bool oneRel = rec.asBool("oneRel");
  Vector<float> blc(rec.toArrayFloat("blc").copy());
  Vector<float> trc(rec.toArrayFloat("trc").copy());
  Vector<bool> fracblc(rec.toArrayBool("fracblc"));
  Vector<bool> fractrc(rec.toArrayBool("fractrc"));
  Vector<int> arblc(rec.toArrayInt("arblc"));
  Vector<int> artrc(rec.toArrayInt("artrc"));
  // If blc,trc is 1-relative, make it 0-relative by subtracting 1.
  // Do it only if absolute non-fractional.
  // The float representation of MimicSource is inaccurate, so
  // it does not harm subtracting one.
  if (oneRel) {
    for (i = 0; i < std::min(blc.size(), fracblc.size()); i++) {
      if (!fracblc[i] && arblc[i] == RegionType::Abs) {
        blc[i]--;
      }
    }
    for (i = 0; i < std::min(trc.size(), fractrc.size()); i++) {
      if (!fractrc[i] && artrc[i] == RegionType::Abs) {
        trc[i]--;
      }
    }
  }
  LCSlicer* regPtr = new LCSlicer(blc, trc, rec.toArrayFloat("inc"), fracblc, fractrc,
                                  rec.toArrayBool("fracinc"), arblc, artrc);
  if (rec.isDefined("comment")) {
    regPtr->setComment(rec.asString("comment"));
  }
  return regPtr;
}

}  // namespace casacore
