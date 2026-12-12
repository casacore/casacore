// # LatticeBase.cc: A non-templated, abstract base class for array-like classes
// # Copyright (C) 1999,2000,2003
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

#include <casacore/lattices/Lattices/LatticeBase.h>
#include <casacore/casa/BasicMath/Math.h>
#include <casacore/casa/Exceptions/Error.h>

#include <string>

namespace casacore {  // # NAMESPACE CASACORE - BEGIN

LatticeBase::~LatticeBase() {}

std::string LatticeBase::imageType() const { return "Lattice"; }

bool LatticeBase::isPersistent() const { return false; }

bool LatticeBase::isPaged() const { return false; }

bool LatticeBase::canReferenceArray() const { return false; }

bool LatticeBase::isWritable() const { return true; }

void LatticeBase::save(const std::string&) const {
  throw AipsError(imageType() + "::save is not implemented");
}

bool LatticeBase::lock(FileLocker::LockType, unsigned int) { return true; }
void LatticeBase::unlock() {}
bool LatticeBase::hasLock(FileLocker::LockType) const { return true; }
void LatticeBase::resync() {}
void LatticeBase::flush() {}
void LatticeBase::tempClose() {}
void LatticeBase::reopen() {}

std::string LatticeBase::name(bool) const { return ""; }

unsigned int LatticeBase::ndim() const { return shape().nelements(); }

size_t LatticeBase::nelements() const { return shape().product(); }

LELCoordinates LatticeBase::lelCoordinates() const { return LELCoordinates(); }

IPosition LatticeBase::doNiceCursorShape(unsigned int maxPixels) const {
  IPosition originalShape(shape());
  unsigned int ndim = originalShape.nelements();
  IPosition cursorShape(ndim);
  if (ndim > 0) {
    cursorShape = 1;
    cursorShape(0) = originalShape(0);
    for (unsigned int i = 1; i < ndim && cursorShape.product() * originalShape(i) <= int(maxPixels);
         i++) {
      cursorShape(i) = originalShape(i);
    }
  }
  return cursorShape;
}

bool LatticeBase::ok() const { return true; }

unsigned int LatticeBase::maximumCacheSize() const { return 0; }

void LatticeBase::setMaximumCacheSize(unsigned int) {}

void LatticeBase::setCacheSizeInTiles(unsigned int) {}

void LatticeBase::setCacheSizeFromPath(const IPosition&, const IPosition&, const IPosition&,
                                       const IPosition&) {}

void LatticeBase::clearCache() {}

void LatticeBase::showCacheStatistics(std::ostream&) const {}

void LatticeBase::throwBoolMath() const {
  throw AipsError("Operator +=, etc. cannot be used for a Boolean lattice");
}

}  // namespace casacore
