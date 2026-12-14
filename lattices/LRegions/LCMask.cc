// # LCMask.cc: Class to define a rectangular mask of interest
// # Copyright (C) 2000,2001,2003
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

#include <casacore/lattices/LRegions/LCMask.h>
#include <casacore/lattices/Lattices/TempLattice.h>
#include <casacore/tables/Tables/TableRecord.h>
#include <casacore/casa/Arrays/Vector.h>
#include <casacore/casa/Exceptions/Error.h>

#include <string>

namespace casacore {  // # NAMESPACE CASACORE - BEGIN

LCMask::LCMask() {}

LCMask::LCMask(const IPosition& lattShape)
    : LCRegionSingle(lattShape),
      itsBox(IPosition(lattShape.nelements(), 0), lattShape - 1, lattShape),
      itsMask(nullptr) {
  setBoundingBox(itsBox.boundingBox());
  itsMask = new TempLattice<bool>(lattShape);
  setMaskPtr(*itsMask);
}

LCMask::LCMask(const IPosition& maskShape, const LCBox& box)
    : LCRegionSingle(box.latticeShape()), itsBox(box), itsMask(nullptr) {
  // Check if box shape and mask shape are equal.
  if (itsBox.shape() != maskShape) {
    throw(
        AipsError("LCMask::LCMask- "
                  "shape of mask and box differ"));
  }
  setBoundingBox(itsBox.boundingBox());
  itsMask = new TempLattice<bool>(maskShape);
  setMaskPtr(*itsMask);
}

LCMask::LCMask(Lattice<bool>& mask)
    : LCRegionSingle(mask.shape()),
      itsBox(IPosition(mask.shape().nelements(), 0), mask.shape() - 1, mask.shape()),
      itsMask(nullptr) {
  setBoundingBox(itsBox.boundingBox());
  itsMask = mask.clone();
  setMaskPtr(*itsMask);
}

LCMask::LCMask(Lattice<bool>& mask, const LCBox& box)
    : LCRegionSingle(box.latticeShape()), itsBox(box) {
  // Check if box shape and mask shape are equal.
  if (itsBox.shape() != mask.shape()) {
    throw(
        AipsError("LCMask::LCMask- "
                  "shape of mask and box differ"));
  }
  setBoundingBox(itsBox.boundingBox());
  itsMask = mask.clone();
  setMaskPtr(*itsMask);
}

LCMask::LCMask(const LCMask& other)
    : LCRegionSingle(other), itsBox(other.itsBox), itsMask(nullptr) {
  itsMask = other.itsMask->clone();
  setMaskPtr(*itsMask);
}

LCMask::~LCMask() { delete itsMask; }

LCMask& LCMask::operator=(const LCMask& that) {
  if (this != &that) {
    LCRegionSingle::operator=(that);
    itsBox = that.itsBox;
    delete itsMask;
    itsMask = nullptr;
    itsMask = that.itsMask->clone();
    setMaskPtr(*itsMask);
  }
  return *this;
}

bool LCMask::equals(const LCRegion& other) const {
  // Check if parent class matches.
  // If so, we can safely cast.
  if (!LCRegionSingle::equals(other)) {
    return false;
  }
  const LCMask& that = (const LCMask&)other;
  // Check the box and mask.
  return (itsBox == that.itsBox && masksEqual(that));
}

LCRegion* LCMask::cloneRegion() const { return new LCMask(*this); }

unsigned int LCMask::advisedMaxPixels() const { return itsMask->advisedMaxPixels(); }

IPosition LCMask::doNiceCursorShape(unsigned int maxPixels) const {
  return itsMask->niceCursorShape(maxPixels);
}

unsigned int LCMask::maximumCacheSize() const { return itsMask->maximumCacheSize(); }

void LCMask::setMaximumCacheSize(unsigned int howManyPixels) {
  itsMask->setMaximumCacheSize(howManyPixels);
}

void LCMask::setCacheSizeFromPath(const IPosition& sliceShape, const IPosition& windowStart,
                                  const IPosition& windowLength, const IPosition& axisPath) {
  itsMask->setCacheSizeFromPath(sliceShape, windowStart, windowLength, axisPath);
}

void LCMask::setCacheSizeInTiles(unsigned int howManyTiles) {
  itsMask->setCacheSizeInTiles(howManyTiles);
}

void LCMask::clearCache() { itsMask->clearCache(); }

void LCMask::showCacheStatistics(std::ostream& os) const { itsMask->showCacheStatistics(os); }

LatticeIterInterface<bool>* LCMask::makeIter(const LatticeNavigator& navigator, bool useRef) const {
  return itsMask->makeIter(navigator, useRef);
}

bool LCMask::lock(FileLocker::LockType type, unsigned int nattempts) {
  // Lock the PagedArray containing the mask.
  return itsMask->lock(type, nattempts);
}
void LCMask::unlock() {
  // Unlock the PagedArray containing the mask.
  itsMask->unlock();
}
bool LCMask::hasLock(FileLocker::LockType type) const { return itsMask->hasLock(type); }
void LCMask::resync() { itsMask->resync(); }

void LCMask::flush() { itsMask->flush(); }

void LCMask::tempClose() { itsMask->tempClose(); }

void LCMask::reopen() { itsMask->reopen(); }

LCRegion* LCMask::doTranslate(const Vector<float>&, const IPosition&) const {
  // An LCMask cannot be translated.
  throw(AipsError("LCMask::translate is not supported"));
  return nullptr;
}

std::string LCMask::className() { return "LCMask"; }

std::string LCMask::type() const { return className(); }

TableRecord LCMask::toRecord(const std::string&) const {
  throw AipsError("LCMask::toRecord is not supported");
  return TableRecord();
  ;
}

bool LCMask::isWritable() const { return itsMask->isWritable(); }

}  // namespace casacore
