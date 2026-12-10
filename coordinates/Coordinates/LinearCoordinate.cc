// # LinearCoordinate.cc: this defines LinearCoordinate
// # Copyright (C) 1997,1998,1999,2000,2001,2003,2004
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

#include <casacore/coordinates/Coordinates/LinearCoordinate.h>
#include <casacore/coordinates/Coordinates/LinearXform.h>

#include <casacore/casa/Exceptions/Error.h>
#include <casacore/casa/Utilities/Assert.h>
#include <casacore/casa/Utilities/LinearSearch.h>
#include <casacore/casa/Utilities/Regex.h>
#include <casacore/casa/Arrays/Matrix.h>
#include <casacore/casa/Arrays/ArrayMath.h>
#include <casacore/casa/Arrays/Vector.h>
#include <casacore/casa/BasicSL/String.h>
#include <casacore/casa/Containers/Record.h>
#include <casacore/casa/BasicMath/Math.h>
#include <casacore/casa/Quanta/Quantum.h>
#include <casacore/casa/Quanta/UnitMap.h>
#include <casacore/casa/Quanta/Unit.h>

#include <casacore/casa/sstream.h>

#include <string>

namespace casacore {  // # NAMESPACE CASACORE - BEGIN

LinearCoordinate::LinearCoordinate(unsigned int naxis) : Coordinate() {
  Vector<double> refVal(naxis), refPix(naxis), incr(naxis);
  Matrix<double> pc(naxis, naxis);
  Vector<std::string> names(naxis), units(naxis);
  //
  pc = 0.0;
  for (unsigned int i = 0; i < naxis; i++) {
    refVal[i] = 0.0;
    refPix[i] = 0.0;
    incr[i] = 1.0;
    pc(i, i) = 1.0;
    units[i] = std::string("");
    names[i] = std::string("");
  }
  //
  makeWCS(wcs_p, naxis, refPix, refVal, incr, pc, units, names);
  //
  setDefaultWorldMixRanges();
}

LinearCoordinate::LinearCoordinate(const Vector<std::string>& names, const Vector<std::string>& units,
                                   const Vector<double>& refVal, const Vector<double>& inc,
                                   const Matrix<double>& pc, const Vector<double>& refPix)
    : Coordinate() {
  unsigned int naxis = names.nelements();
  makeWCS(wcs_p, naxis, refPix, refVal, inc, pc, units, names);
  //
  setDefaultWorldMixRanges();
}

LinearCoordinate::LinearCoordinate(const Vector<std::string>& names,
                                   const Vector<Quantum<double>>& refVal,
                                   const Vector<Quantum<double>>& inc, const Matrix<double>& pc,
                                   const Vector<double>& refPix)
    : Coordinate() {
  // Check dimensions

  const unsigned int n = names.nelements();
  AlwaysAssert(refVal.nelements() == n && inc.nelements() == n && pc.nrow() == n &&
                   pc.ncolumn() == n && refPix.nelements() == n,
               AipsError);
  //
  Vector<double> cdelt(n), crval(n);
  Vector<std::string> units(n);
  for (unsigned int i = 0; i < n; i++) {
    if (refVal[i].isConform(inc[i])) {
      // Assign

      units[i] = refVal[i].getUnit();
      crval[i] = refVal[i].getValue();

      // Convert inc to units of refVal

      cdelt[i] = inc[i].getValue(Unit(units[i]));
    } else {
      throw(AipsError("Units of reference value and increment inconsistent"));
    }
  }
  //
  makeWCS(wcs_p, n, refPix, crval, cdelt, pc, units, names);
  //
  setDefaultWorldMixRanges();
}

LinearCoordinate::LinearCoordinate(const ::wcsprm& wcs, bool oneRel) : Coordinate() {
  // Test only holds linear wcs structure

  // Copy WCS structure.  Flag 1 means allocate memory

  wcs_p.flag = -1;
  copy_wcs(wcs, wcs_p);
  set_wcs(wcs_p);
  //
  for (int i = 0; i < wcs_p.naxis; i++) {
    // Make 0-rel

    if (oneRel) wcs_p.crpix[i] -= 1.0;

    // Fix up FITS units case

    std::string name(wcs.cunit[i]);
    Unit u(name);
    Unit u2 = UnitMap::fromFITS(u);
    strncpy(wcs_p.cunit[i], u2.getName().c_str(), 9);
  }
  //
  setDefaultWorldMixRanges();
}

LinearCoordinate::LinearCoordinate(const LinearCoordinate& other) : Coordinate(other) {
  wcs_p.flag = -1;  // Indicates not initialized
  copy(other);
}

LinearCoordinate& LinearCoordinate::operator=(const LinearCoordinate& other) {
  if (this != &other) {
    Coordinate::operator=(other);
    copy(other);
  }
  return *this;
}

LinearCoordinate::~LinearCoordinate() {
  if (wcs_p.flag != -1) {
    wcsfree(&wcs_p);
  }
}

Coordinate::Type LinearCoordinate::type() const { return Coordinate::LINEAR; }

std::string LinearCoordinate::showType() const { return std::string("Linear"); }

unsigned int LinearCoordinate::nPixelAxes() const { return wcs_p.naxis; }

unsigned int LinearCoordinate::nWorldAxes() const { return nPixelAxes(); }

bool LinearCoordinate::toWorld(Vector<double>& world, const Vector<double>& pixel, bool) const {
  return toWorldWCS(world, pixel, wcs_p);
}

bool LinearCoordinate::toPixel(Vector<double>& pixel, const Vector<double>& world) const {
  return toPixelWCS(pixel, world, wcs_p);
}

Vector<std::string> LinearCoordinate::worldAxisNames() const {
  const unsigned int n = nPixelAxes();
  Vector<std::string> tmp(n);
  for (unsigned int i = 0; i < n; i++) {
    tmp[i] = std::string(wcs_p.ctype[i]);
  }
  return tmp;
}

Vector<std::string> LinearCoordinate::worldAxisUnits() const {
  const unsigned int n = nWorldAxes();
  Vector<std::string> tmp(n);
  for (unsigned int i = 0; i < n; i++) {
    tmp[i] = std::string(wcs_p.cunit[i]);
  }
  return tmp;
}

Vector<double> LinearCoordinate::referenceValue() const {
  const unsigned int n = nWorldAxes();
  Vector<double> tmp(n);
  for (unsigned int i = 0; i < n; i++) {
    tmp[i] = wcs_p.crval[i];
  }
  return tmp;
}

Vector<double> LinearCoordinate::increment() const {
  const unsigned int n = nWorldAxes();
  Vector<double> tmp(n);
  for (unsigned int i = 0; i < n; i++) {
    tmp[i] = wcs_p.cdelt[i];
  }
  return tmp;
}

Matrix<double> LinearCoordinate::linearTransform() const {
  Matrix<double> tmp;
  pcToXform(tmp, wcs_p);
  return tmp;
}

Vector<double> LinearCoordinate::referencePixel() const {
  const unsigned int n = nPixelAxes();
  Vector<double> tmp(n);
  for (unsigned int i = 0; i < n; i++) {
    tmp[i] = wcs_p.crpix[i];
  }
  return tmp;
}

bool LinearCoordinate::setWorldAxisNames(const Vector<std::string>& names) {
  bool ok = (names.nelements() == nWorldAxes());
  if (!ok) {
    set_error("names vector has the wrong size");
  } else {
    for (unsigned int i = 0; i < nWorldAxes(); i++) {
      strcpy(wcs_p.ctype[i], names[i].c_str());
    }
  }
  //
  return ok;
}

bool LinearCoordinate::setWorldAxisUnits(const Vector<std::string>& units) {
  Vector<double> d1 = increment();
  bool ok = Coordinate::setWorldAxisUnits(units);
  if (ok) {
    for (unsigned int i = 0; i < nWorldAxes(); i++) {
      strcpy(wcs_p.cunit[i], units[i].c_str());
    }

    // Presently wcs does not actually do anything with units

    set_wcs(wcs_p);
  }
  return ok;
}

bool LinearCoordinate::overwriteWorldAxisUnits(const Vector<std::string>& units) {
  bool ok = units.nelements() == nWorldAxes();
  if (ok) {
    for (unsigned int i = 0; i < nWorldAxes(); i++) {
      strcpy(wcs_p.cunit[i], units[i].c_str());
    }
  } else {
    set_error("units vector has the wrong size");
  }
  return ok;
}

bool LinearCoordinate::setReferencePixel(const Vector<double>& refPix) {
  bool ok = (refPix.nelements() == nWorldAxes());
  if (!ok) {
    set_error("reference pixel vector has the wrong size");
  } else {
    for (unsigned int i = 0; i < nWorldAxes(); i++) {
      wcs_p.crpix[i] = refPix[i];
    }
    set_wcs(wcs_p);
  }
  return ok;
}

bool LinearCoordinate::setLinearTransform(const Matrix<double>& pc) {
  bool ok = (pc.nrow() == nWorldAxes() && pc.ncolumn() == nWorldAxes());
  if (!ok) {
    set_error("Transform matrix has the wrong size");
  } else {
    xFormToPC(wcs_p, pc);
    set_wcs(wcs_p);
  }
  //
  return ok;
}

bool LinearCoordinate::setIncrement(const Vector<double>& inc) {
  bool ok = (inc.nelements() == nWorldAxes());
  if (!ok) {
    set_error("increment vector has the wrong size");
  } else {
    for (unsigned int i = 0; i < nWorldAxes(); i++) {
      wcs_p.cdelt[i] = inc[i];
    }
    set_wcs(wcs_p);
  }

  return ok;
}

bool LinearCoordinate::setReferenceValue(const Vector<double>& refval) {
  bool ok = (refval.nelements() == nWorldAxes());
  if (!ok) {
    set_error("reference value vector has the wrong size");
  } else {
    for (unsigned int i = 0; i < nWorldAxes(); i++) {
      wcs_p.crval[i] = refval[i];
    }
    set_wcs(wcs_p);
  }
  //
  return ok;
}

bool LinearCoordinate::near(const Coordinate& other, double tol) const {
  Vector<int> excludeAxes;
  return near(other, excludeAxes, tol);
}

bool LinearCoordinate::near(const Coordinate& other, const Vector<int>& excludeAxes,
                            double tol) const {
  if (other.type() != this->type()) {
    set_error("Comparison is not with another LinearCoordinate");
    return false;
  }

  const LinearCoordinate& lCoord = dynamic_cast<const LinearCoordinate&>(other);

  // Check descriptor vector lengths

  Vector<std::string> names1(worldAxisNames());
  Vector<std::string> names2(lCoord.worldAxisNames());
  Vector<std::string> units1(worldAxisUnits());
  Vector<std::string> units2(lCoord.worldAxisUnits());
  Vector<double> crval1(referenceValue());
  Vector<double> crval2(lCoord.referenceValue());
  Vector<double> cdelt1(increment());
  Vector<double> cdelt2(lCoord.increment());
  Vector<double> crpix1(referencePixel());
  Vector<double> crpix2(lCoord.referencePixel());
  //
  if (names1.nelements() != names2.nelements()) {
    set_error("The LinearCoordinates have differing numbers of world axis names");
    return false;
  }
  if (units1.nelements() != units2.nelements()) {
    set_error("The LinearCoordinates have differing numbers of axis units");
    return false;
  }
  if (crval1.nelements() != crval2.nelements()) {
    set_error("The LinearCoordinates have differing numbers of reference values");
    return false;
  }
  if (cdelt1.nelements() != cdelt2.nelements()) {
    set_error("The LinearCoordinates have differing numbers of increments");
    return false;
  }
  if (crpix1.nelements() != crpix2.nelements()) {
    set_error("The LinearCoordinates have differing numbers of reference pixels");
    return false;
  }

  // Number of pixel and world axes is the same for a LinearCoordinate
  // Add an assertion check should this change.  Other code in LC has
  // checked that all the vectors we are comparing have the same
  // length as nPixelAxes()

  AlwaysAssert(nPixelAxes() == nWorldAxes(), AipsError);
  Vector<bool> exclude(nPixelAxes());
  exclude = false;
  bool found;
  unsigned int j = 0;
  unsigned int i;
  for (i = 0; i < nPixelAxes(); i++) {
    if (linearSearch(found, excludeAxes, int(i), excludeAxes.nelements()) >= 0) exclude(j++) = true;
  }

  // Check the descriptors

  ostringstream oss;
  for (i = 0; i < names1.nelements(); i++) {
    if (!exclude(i)) {
      //
      // the to/from FITS header conversion will convert linear axis
      // names to upper case.  So to prevent that reflection failing,
      // test on upper case only.  Also we need to strip off
      // trailing white space (FITS length will be 8 chars)
      //
      {
        std::string x1 = names1(i);
        ToUpperCaseInPlace(x1);
        std::string x2 = names2(i);
        ToUpperCaseInPlace(x2);
        //
        size_t i1 = x1.find_first_of(kExtendedWhiteSpaceCharacters);
        if (i1 == std::string::npos) i1 = x1.length();
        size_t i2 = x2.find_first_of(kExtendedWhiteSpaceCharacters);
        if (i2 == std::string::npos) i2 = x2.length();
        //
        std::string y1 = x1.substr(0, i1);
        std::string y2 = x2.substr(0, i2);
        //
        if (y1 != y2) {
          oss << "The LinearCoordinates have differing axis names for axis " << i;
          set_error(oss.str());
          return false;
        }
      }
    }
  }
  for (i = 0; i < units1.nelements(); i++) {
    if (!exclude(i)) {
      // This is bad.  After reading from FITS, the units are upper case.
      // So we cannot distinguish between a unit which is the same letter
      // but case different if its been throgh FITS...

      {
        std::string x1 = units1(i);
        ToUpperCaseInPlace(x1);
        std::string x2 = units2(i);
        ToUpperCaseInPlace(x2);
        //
        size_t i1 = x1.find_first_of(kExtendedWhiteSpaceCharacters);
        if (i1 == std::string::npos) i1 = x1.length();
        size_t i2 = x2.find_first_of(kExtendedWhiteSpaceCharacters);
        if (i2 == std::string::npos) i2 = x2.length();
        //
        std::string y1 = std::string(x1.substr(0, i1));
        std::string y2 = std::string(x2.substr(0, i2));
        if (y1 != y2) {
          oss << "The LinearCoordinates have differing axis units for axis " << i;
          set_error(oss.str());
          return false;
        }
      }
    }
  }
  for (i = 0; i < crval1.nelements(); i++) {
    if (!exclude(i)) {
      if (!casacore::near(crval1[i], crval2[i], tol)) {
        oss << "The LinearCoordinates have differing reference values for axis " << i << ", "
            << crval1[i] << " vs. " << crval2[i];
        set_error(oss.str());
        return false;
      }
      if (!casacore::near(cdelt1[i], cdelt2[i], tol)) {
        oss << "The LinearCoordinates have differing increments for axis " << i << ", " << cdelt1[i]
            << " vs. " << cdelt2[i];
        set_error(oss.str());
        return false;
      }
      if (!casacore::near(crpix1[i], crpix2[i], tol)) {
        oss << "The LinearCoordinates have differing reference values for axis " << i << ", "
            << crpix1[i] << " vs. " << crpix2[i];
        set_error(oss.str());
        return false;
      }
    }
  }
  //
  // Check the matrix.

  Matrix<double> pc1 = linearTransform();
  Matrix<double> pc2 = lCoord.linearTransform();
  if (pc1.nrow() != pc2.nrow()) {
    set_error(std::string("The LinearCoordinates have different PC matrix shapes"));
    return false;
  }
  if (pc1.ncolumn() != pc2.ncolumn()) {
    set_error(std::string("The LinearCoordinates have different PC matrix shapes"));
    return false;
  }

  // Compare row by row.  An axis will turn up in the PC matrix in any row
  // or column with that number.  E.g., values pertaining to axis "i" will
  // be found in all entries of row "i" and all entries of column "i".

  for (unsigned int j = 0; j < pc1.nrow(); j++) {
    Vector<double> row1 = pc1.row(j);
    Vector<double> row2 = pc2.row(j);
    if (!exclude(j)) {
      for (unsigned int i = 0; i < row1.nelements(); i++) {
        if (!exclude(i)) {
          if (!casacore::near(row1(i), row2(i), tol)) {
            set_error(std::string("The LinearCoordinates have different PC matrices"));
            return false;
          }
        }
      }
    }
  }
  //
  return true;
}

bool LinearCoordinate::save(RecordInterface& container, const std::string& fieldName) const {
  bool ok = (!container.isDefined(fieldName));
  if (ok) {
    Record subrec;
    subrec.define("crval", referenceValue());
    subrec.define("crpix", referencePixel());
    subrec.define("cdelt", increment());
    subrec.define("pc", linearTransform());
    subrec.define("axes", worldAxisNames());
    subrec.define("units", worldAxisUnits());
    //
    container.defineRecord(fieldName, subrec);
  }
  return ok;
}

LinearCoordinate* LinearCoordinate::restore(const RecordInterface& container,
                                            const std::string& fieldName) {
  if (!container.isDefined(fieldName)) {
    return nullptr;
  }
  //
  Record subrec(container.asRecord(fieldName));

  // We should probably do more type-checking as well as checking
  // for existence of the fields.

  Vector<double> crval(subrec.toArrayDouble("crval"));
  //
  if (!subrec.isDefined("crpix")) {
    return nullptr;
  }
  Vector<double> crpix(subrec.toArrayDouble("crpix"));
  //
  if (!subrec.isDefined("cdelt")) {
    return nullptr;
  }
  Vector<double> cdelt(subrec.toArrayDouble("cdelt"));
  //
  if (!subrec.isDefined("pc")) {
    return nullptr;
  }
  Matrix<double> pc(subrec.toArrayDouble("pc"));
  //
  if (!subrec.isDefined("axes")) {
    return nullptr;
  }
  Vector<std::string> axes;
  subrec.get("axes", axes);
  //
  if (!subrec.isDefined("units")) {
    return nullptr;
  }
  Vector<std::string> units;
  subrec.get("units", units);
  //
  LinearCoordinate* pLinear = new LinearCoordinate(axes, units, crval, cdelt, pc, crpix);
  AlwaysAssert(pLinear, AipsError);
  return pLinear;
}

Coordinate* LinearCoordinate::clone() const { return new LinearCoordinate(*this); }

Coordinate* LinearCoordinate::makeFourierCoordinate(const Vector<bool>& axes,
                                                    const Vector<int>& shape) const
//
// axes says which axes in the coordinate are to be transformed
// shape is the shape of the image for all axes in this coordinate
//
{
  if (axes.nelements() != nPixelAxes()) {
    set_error("Invalid number of specified axes");
    return nullptr;
  }
  unsigned int nT = 0;
  for (unsigned int i = 0; i < nPixelAxes(); i++)
    if (axes[i]) nT++;
  if (nT == 0) {
    set_error("You have not specified any axes to transform");
    return nullptr;
  }
  //
  if (shape.nelements() != nPixelAxes()) {
    set_error("Invalid number of elements in shape");
    return nullptr;
  }

  // Find the canonical input units that we should convert to.
  // Find the Fourier coordinate names and units

  const Vector<std::string>& units(worldAxisUnits());
  const Vector<std::string>& names(worldAxisNames());
  //
  Vector<std::string> unitsCanon(worldAxisUnits().copy());
  Vector<std::string> unitsOut = worldAxisUnits().copy();
  Vector<std::string> namesOut(worldAxisNames().copy());
  //
  Vector<double> crval2(referenceValue().copy());
  Vector<double> crpix(referencePixel().copy());
  Vector<double> scale(nPixelAxes(), 1.0);
  //
  for (unsigned int i = 0; i < nPixelAxes(); i++) {
    if (axes[i]) {
      crval2[i] = 0.0;
      Coordinate::fourierUnits(namesOut[i], unitsOut[i], unitsCanon[i], Coordinate::LINEAR, i,
                               units[i], names[i]);
      scale[i] = 1.0 / double(shape[i]);
      crpix[i] = int(shape[i] / 2);
    }
  }

  // Make a copy of ourselves so we can change the units.  Otherwise we
  // could make this function non-const and then put it back

  LinearCoordinate lc = *this;
  if (!lc.setWorldAxisUnits(unitsCanon)) {
    set_error("Could not set world axis units");
    return nullptr;
  }

  // Now create the new LinearCoordinate, using the LinearXform class
  // to invert the coordinate matrices

  LinearXform linear(referencePixel(), increment(), linearTransform());
  //
  std::string errMsg;
  LinearXform* pLinearF = linear.fourierInvert(errMsg, axes, crpix, scale);
  if (pLinearF == nullptr) {
    set_error(errMsg);
    return nullptr;
  }
  //
  LinearCoordinate* pLinear = new LinearCoordinate(namesOut, unitsOut, crval2, pLinearF->cdelt(),
                                                   pLinearF->pc(), pLinearF->crpix());
  delete pLinearF;
  return pLinear;
}

void LinearCoordinate::makeWCS(::wcsprm& wcs, unsigned int naxis, const Vector<double>& refPix,
                               const Vector<double>& refVal, const Vector<double>& incr,
                               const Matrix<double>& pc, const Vector<std::string>& units,
                               const Vector<std::string>& names) {
  AlwaysAssert(refPix.nelements() == naxis && refVal.nelements() == naxis &&
                   incr.nelements() == naxis && pc.nrow() == naxis && pc.ncolumn() == naxis &&
                   units.nelements() == naxis && names.nelements() == naxis,
               AipsError);

  // Set up wcs structure internals

  wcs.flag = -1;
  init_wcs(wcs, naxis);

  // Assign values

  for (unsigned int i = 0; i < naxis; i++) {
    wcs.crpix[i] = refPix[i];
    wcs.crval[i] = refVal[i];
    wcs.cdelt[i] = incr[i];
    strcpy(wcs.ctype[i], names[i].c_str());
    strcpy(wcs.cunit[i], units[i].c_str());
  }
  xFormToPC(wcs, pc);

  // Set the rest of the wcs structure

  set_wcs(wcs);
}

void LinearCoordinate::copy(const LinearCoordinate& other) {
  // Copy WCS structure.  Flag 1 means allocate memory

  if (wcs_p.flag != -1) {
    wcsfree(&wcs_p);
  }
  copy_wcs(other.wcs_p, wcs_p);
  set_wcs(wcs_p);
}

}  // namespace casacore
