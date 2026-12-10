// # ExtendLattice.cc: A subset of a Lattice
// # Copyright (C) 2001,2003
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

#ifndef LATTICES_EXTENDLATTICE_TCC
#define LATTICES_EXTENDLATTICE_TCC

#include <casacore/lattices/Lattices/ExtendLattice.h>
#include <casacore/lattices/Lattices/LatticeIterInterface.h>
#include <casacore/casa/Arrays/IPosition.h>
#include <casacore/casa/Utilities/Assert.h>
#include <casacore/casa/Exceptions/Error.h>

#include <string>

namespace casacore {  // # NAMESPACE CASACORE - BEGIN

template <class T>
ExtendLattice<T>::ExtendLattice()
    : itsLatticePtr(0), itsMaskLatPtr(0), itsHasPixelMask(false), itsPixelMask(nullptr) {}

template <class T>
ExtendLattice<T>::ExtendLattice(const Lattice<T>& lattice, const IPosition& newShape,
                                const IPosition& newAxes, const IPosition& stretchAxes)
    : itsExtendSpec(lattice.shape(), newShape, newAxes, stretchAxes) {
  setPtr(lattice.clone(), nullptr);
}

template <class T>
ExtendLattice<T>::ExtendLattice(const MaskedLattice<T>& lattice, const IPosition& newShape,
                                const IPosition& newAxes, const IPosition& stretchAxes)
    : itsExtendSpec(lattice.shape(), newShape, newAxes, stretchAxes) {
  setPtr(nullptr, lattice.cloneML());
}

template <class T>
ExtendLattice<T>::ExtendLattice(const ExtendLattice<T>& other)
    : MaskedLattice<T>(), itsLatticePtr(nullptr), itsMaskLatPtr(nullptr), itsPixelMask(nullptr) {
  operator=(other);
}

template <class T>
ExtendLattice<T>::~ExtendLattice() {
  // Note that itsMaskLatPtr (if filled in) always points to the same
  // object as itsLatticePtr, so it does not need to be deleted.
  delete itsLatticePtr;
  delete itsPixelMask;
}

template <class T>
ExtendLattice<T>& ExtendLattice<T>::operator=(const ExtendLattice<T>& other) {
  if (this != &other) {
    delete itsLatticePtr;
    itsLatticePtr = other.itsLatticePtr;
    itsMaskLatPtr = other.itsMaskLatPtr;
    if (itsMaskLatPtr != nullptr) {
      itsMaskLatPtr = itsMaskLatPtr->cloneML();
      itsLatticePtr = itsMaskLatPtr;
    } else if (itsLatticePtr != nullptr) {
      itsLatticePtr = itsLatticePtr->clone();
    }
    delete itsPixelMask;
    itsHasPixelMask = other.itsHasPixelMask;
    itsExtendSpec = other.itsExtendSpec;
  }
  return *this;
}

template <class T>
MaskedLattice<T>* ExtendLattice<T>::cloneML() const {
  return new ExtendLattice<T>(*this);
}

template <class T>
void ExtendLattice<T>::setPtr(Lattice<T>* latticePtr, MaskedLattice<T>* maskLatPtr) {
  itsHasPixelMask = false;
  itsPixelMask = nullptr;
  if (maskLatPtr == nullptr) {
    itsLatticePtr = latticePtr;
    itsMaskLatPtr = nullptr;
  } else {
    itsLatticePtr = maskLatPtr;
    if (!maskLatPtr->isMasked()) {
      itsMaskLatPtr = nullptr;
    } else {
      itsMaskLatPtr = maskLatPtr;
      itsHasPixelMask = itsMaskLatPtr->hasPixelMask();
    }
  }
}

template <class T>
bool ExtendLattice<T>::isMasked() const {
  return (itsMaskLatPtr != nullptr);
}

template <class T>
bool ExtendLattice<T>::isPersistent() const {
  return false;
}

template <class T>
bool ExtendLattice<T>::isPaged() const {
  return itsLatticePtr->isPaged();
}

template <class T>
bool ExtendLattice<T>::isWritable() const {
  return false;
}

template <class T>
bool ExtendLattice<T>::lock(FileLocker::LockType type, unsigned int nattempts) {
  return itsLatticePtr->lock(type, nattempts);
}
template <class T>
void ExtendLattice<T>::unlock() {
  itsLatticePtr->unlock();
}
template <class T>
bool ExtendLattice<T>::hasLock(FileLocker::LockType type) const {
  return itsLatticePtr->hasLock(type);
}
template <class T>
void ExtendLattice<T>::resync() {
  itsLatticePtr->resync();
}

template <class T>
void ExtendLattice<T>::flush() {
  itsLatticePtr->flush();
}

template <class T>
void ExtendLattice<T>::tempClose() {
  itsLatticePtr->tempClose();
}

template <class T>
void ExtendLattice<T>::reopen() {
  itsLatticePtr->reopen();
}

template <class T>
bool ExtendLattice<T>::hasPixelMask() const {
  return itsHasPixelMask;
}

template <class T>
const Lattice<bool>& ExtendLattice<T>::pixelMask() const {
  return ((const ExtendLattice<T>*)this)->pixelMask();
}
template <class T>
Lattice<bool>& ExtendLattice<T>::pixelMask() {
  if (!itsHasPixelMask) {
    throw(AipsError("ExtendLattice::pixelMask - no pixelmask available"));
  }
  // Construct the pixelmask (as an extension of the parent pixelmask)
  // if that is not done yet.
  if (itsPixelMask == nullptr) {
    Lattice<bool>& fullMask = itsMaskLatPtr->pixelMask();
    itsPixelMask = new ExtendLattice<bool>(fullMask, itsExtendSpec.newShape(),
                                           itsExtendSpec.newAxes(), itsExtendSpec.stretchAxes());
  }
  return *itsPixelMask;
}

template <class T>
const LatticeRegion* ExtendLattice<T>::getRegionPtr() const {
  return nullptr;
}

template <class T>
IPosition ExtendLattice<T>::shape() const {
  return itsExtendSpec.newShape();
}

template <class T>
std::string ExtendLattice<T>::name(bool stripPath) const {
  return itsLatticePtr->name(stripPath);
}

template <class T>
bool ExtendLattice<T>::doGetSlice(Array<T>& buffer, const Slicer& section) {
  IPosition shape;
  Slicer newSect = itsExtendSpec.convert(shape, section);
  Array<T> tmpbuf(newSect.length());
  itsLatticePtr->doGetSlice(tmpbuf, newSect);
  // Reform tmpbuf, so it has the same dimensionality as buffer.
  Array<T> data = tmpbuf.reform(shape);
  // Now we have to extend tmpbuf along all extend axes.
  const IPosition& length = section.length();
  buffer.resize(length);
  IPosition pos(buffer.ndim(), 0);
  IPosition end(buffer.shape() - 1);
  // # Iterate along the extendAxes through the buffer.
  const IPosition extendAxes = itsExtendSpec.extendAxes();
  unsigned int nre = extendAxes.nelements();
  for (;;) {
    unsigned int i;
    for (i = 0; i < nre; i++) {
      end(extendAxes(i)) = pos(extendAxes(i));
    }
    // # Set each section of the buffer to the data.
    buffer(pos, end) = data;
    // # Go to the next section.
    for (i = 0; i < nre; i++) {
      if (++pos(extendAxes(i)) < length(extendAxes(i))) {
        break;
      }
      // This dimension is done. Reset it and continue with the next.
      pos(extendAxes(i)) = 0;
    }
    // # End the iteration when all dimensions are done.
    if (i == nre) {
      break;
    }
  }
  return false;
}

template <class T>
void ExtendLattice<T>::doPutSlice(const Array<T>&, const IPosition&, const IPosition&) {
  throw(AipsError("ExtendLattice::putSlice - non-writable lattice"));
}

template <class T>
unsigned int ExtendLattice<T>::advisedMaxPixels() const {
  return itsLatticePtr->advisedMaxPixels();
}

template <class T>
IPosition ExtendLattice<T>::doNiceCursorShape(unsigned int maxPixels) const {
  IPosition cursorShape(itsLatticePtr->niceCursorShape(maxPixels));
  return itsExtendSpec.convertNew(cursorShape);
}

template <class T>
bool ExtendLattice<T>::doGetMaskSlice(Array<bool>& buffer, const Slicer& section) {
  // When lattice has no mask, set mask to true.
  if (itsMaskLatPtr == nullptr) {
    buffer = true;
    return false;
  }
  IPosition shape;
  Slicer newSect = itsExtendSpec.convert(shape, section);
  Array<bool> tmpbuf(newSect.length());
  itsMaskLatPtr->doGetMaskSlice(tmpbuf, newSect);
  // Reform tmpbuf, so it has the same dimensionality as buffer.
  Array<bool> data = tmpbuf.reform(shape);
  // Now we have to extend tmpbuf along all extend axes.
  const IPosition& length = section.length();
  buffer.resize(length);
  IPosition pos(buffer.ndim(), 0);
  IPosition end(buffer.shape() - 1);
  // # Iterate along the extendAxes through the buffer.
  const IPosition extendAxes = itsExtendSpec.extendAxes();
  unsigned int nre = extendAxes.nelements();
  for (;;) {
    unsigned int i;
    for (i = 0; i < nre; i++) {
      end(extendAxes(i)) = pos(extendAxes(i));
    }
    // # Set each section of the buffer to the data.
    buffer(pos, end) = data;
    // # Go to the next section.
    for (i = 0; i < nre; i++) {
      if (++pos(extendAxes(i)) < length(extendAxes(i))) {
        break;
      }
      // This dimension is done. Reset it and continue with the next.
      pos(extendAxes(i)) = 0;
    }
    // # End the iteration when all dimensions are done.
    if (i == nre) {
      break;
    }
  }
  return false;
}

template <class T>
bool ExtendLattice<T>::ok() const {
  return itsLatticePtr->ok();
}

}  // namespace casacore

#endif
