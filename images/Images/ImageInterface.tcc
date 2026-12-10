// # ImageInterface.cc: defines the Image base class non pure virtual stuff
// # Copyright (C) 1996,1997,1998,1999,2000,2001,2003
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

#ifndef IMAGES_IMAGEINTERFACE_TCC
#define IMAGES_IMAGEINTERFACE_TCC

#include <casacore/casa/aips.h>
#include <casacore/casa/Arrays/Vector.h>  // Put these early to work around g++ bug
#include <casacore/casa/Arrays/Matrix.h>

#include <casacore/coordinates/Coordinates/StokesCoordinate.h>

#include <casacore/images/Images/ImageInterface.h>
#include <casacore/images/Images/LELImageCoord.h>
#include <casacore/images/Regions/ImageRegion.h>
#include <casacore/lattices/LRegions/LCRegion.h>
#include <casacore/lattices/LRegions/LCBox.h>
#include <casacore/lattices/Lattices/SubLattice.h>
#include <casacore/lattices/Lattices/LatticeIterator.h>

#include <casacore/casa/Arrays/ArrayMath.h>
#include <casacore/casa/IO/ArrayIO.h>
#include <casacore/casa/Containers/RecordInterface.h>
#include <casacore/casa/Utilities/Assert.h>
#include <casacore/casa/sstream.h>
#include <casacore/casa/Containers/Record.h>
#include <casacore/lattices/LRegions/LCBox.h>
#include <casacore/lattices/Lattices/SubLattice.h>
#include <casacore/lattices/Lattices/TiledShape.h>

#include <string>

namespace casacore {  // # NAMESPACE CASACORE - BEGIN

template <class T>
ImageInterface<T>::ImageInterface() : regHandPtr_p(nullptr) {
  regHandPtr_p = new RegionHandler();
}

template <class T>
ImageInterface<T>::ImageInterface(const RegionHandler& regHand) : regHandPtr_p(nullptr) {
  regHandPtr_p = regHand.clone();
  regHandPtr_p->setObjectPtr(this);
}

template <class T>
ImageInterface<T>::ImageInterface(const ImageInterface& other)
    : MaskedLattice<T>(other),
      coords_p(other.coords_p),
      log_p(other.log_p),
      imageInfo_p(other.imageInfo_p),
      unit_p(other.unit_p),
      miscInfo_p(other.miscInfo_p),
      regHandPtr_p(nullptr) {
  regHandPtr_p = other.regHandPtr_p->clone();
  regHandPtr_p->setObjectPtr(this);
}

template <class T>
ImageInterface<T>& ImageInterface<T>::operator=(const ImageInterface& other) {
  if (this != &other) {
    MaskedLattice<T>::operator=(other);
    coords_p = other.coords_p;
    log_p = other.log_p;
    imageInfo_p = other.imageInfo_p;
    unit_p = other.unit_p;
    miscInfo_p = other.miscInfo_p;
    delete regHandPtr_p;
    regHandPtr_p = nullptr;
    regHandPtr_p = other.regHandPtr_p->clone();
    regHandPtr_p->setObjectPtr(this);
  }
  return *this;
}

template <class T>
ImageInterface<T>::~ImageInterface() {
  delete regHandPtr_p;
}

template <class T>
MaskedLattice<T>* ImageInterface<T>::cloneML() const {
  return cloneII();
}

// reset coords
template <class T>
bool ImageInterface<T>::setCoordinateInfo(const CoordinateSystem& coords) {
  ostringstream errmsg;
  errmsg << "Cannot set coordinate system: ";
  bool ok = (coords.nPixelAxes() == shape().nelements());
  if (!ok) {
    errmsg << "coords.nPixelAxes() == " << coords.nPixelAxes()
           << ", image.ndim() == " << shape().nelements();
  } else {
    // Check that the shape is compatible with the stokes coordinates
    int stkcrd = -1;
    while (ok && (stkcrd = coords.findCoordinate(Coordinate::STOKES, stkcrd)) >= 0) {
      ok = true;
      int axis = coords.pixelAxes(stkcrd)(0);
      const StokesCoordinate& stokes = coords.stokesCoordinate(stkcrd);
      if (axis >= 0) {
        int nstokes = stokes.stokes().nelements();
        int axislength = shape()(axis);
        if (axislength > nstokes) {
          ok = false;
          errmsg << "Stokes axis is length " << axislength << " but we only have " << nstokes
                 << " stokes values in Stokes Coordinate " << stkcrd << endl;
        }
      }
    }
  }
  if (ok) {
    coords_p = coords;
    LogIO os;
    os << LogIO::DEBUGGING << "Changing coordinate system:\n"
       << "        ndim = " << shape().nelements() << endl
       << "        axes = " << coords_p.worldAxisNames() << endl
       << "     ref val = " << coords_p.referenceValue() << endl
       << "     ref pix = " << coords_p.referencePixel() << endl
       << "       delta = " << coords_p.increment() << " units = " << coords_p.worldAxisUnits()
       << endl
       << "linear xfrom = " << coords_p.linearTransform() << LogIO::POST;
  } else {
    LogIO os;
    os << LogIO::SEVERE << errmsg.str() << LogIO::POST;
  }
  return ok;
}

template <class T>
LELCoordinates ImageInterface<T>::lelCoordinates() const {
  return LELCoordinates(new LELImageCoord(coords_p, imageInfo_p, units(), miscInfo_p));
}

template <class T>
ImageRegion ImageInterface<T>::makeMask(const std::string& name, bool defineAsRegion,
                                        bool setAsDefaultMask, bool initialize, bool value) {
  ImageRegion region = regHandPtr_p->makeMask(*this, name);
  if (initialize) {
    region.asMask().set(value);
  }
  if (defineAsRegion) {
    defineRegion(name, region, RegionHandler::Masks);
    if (setAsDefaultMask) {
      setDefaultMask(name);
    }
  }
  return region;
}

template <class T>
void ImageInterface<T>::defineRegion(const std::string& name, const ImageRegion& region,
                                     RegionHandler::GroupType type, bool overwrite) {
  regHandPtr_p->defineRegion(name, region, type, overwrite);
}
template <class T>
bool ImageInterface<T>::hasRegion(const std::string& name, RegionHandler::GroupType type) const {
  return regHandPtr_p->hasRegion(name, type);
}
template <class T>
ImageRegion* ImageInterface<T>::getImageRegionPtr(const std::string& name,
                                                  RegionHandler::GroupType type,
                                                  bool throwIfUnknown) const {
  return regHandPtr_p->getRegion(name, type, throwIfUnknown);
}
template <class T>
void ImageInterface<T>::renameRegion(const std::string& newName, const std::string& oldName,
                                     RegionHandler::GroupType type, bool throwIfUnknown) {
  regHandPtr_p->renameRegion(newName, oldName, type, throwIfUnknown);
}
template <class T>
void ImageInterface<T>::removeRegion(const std::string& name, RegionHandler::GroupType type,
                                     bool throwIfUnknown) {
  regHandPtr_p->removeRegion(name, type, throwIfUnknown);
}
template <class T>
Vector<std::string> ImageInterface<T>::regionNames(RegionHandler::GroupType type) const {
  return regHandPtr_p->regionNames(type);
}

template <class T>
void ImageInterface<T>::setDefaultMask(const std::string& name) {
  regHandPtr_p->setDefaultMask(name);
}
template <class T>
std::string ImageInterface<T>::getDefaultMask() const {
  return regHandPtr_p->getDefaultMask();
}

template <class T>
void ImageInterface<T>::useMask(MaskSpecifier) {
  throw AipsError("ImageInterface::useMask - not implemented");
}

template <class T>
ImageRegion ImageInterface<T>::getRegion(const std::string& regionName,
                                         RegionHandler::GroupType type) const {
  ImageRegion* regptr = getImageRegionPtr(regionName, type, true);
  ImageRegion reg(*regptr);
  delete regptr;
  return reg;
}

template <class T>
std::string ImageInterface<T>::makeUniqueRegionName(const std::string& rootName,
                                                    unsigned int startNumber) const {
  return regHandPtr_p->makeUniqueRegionName(rootName, startNumber);
}

template <class T>
void ImageInterface<T>::setImageInfoMember(const ImageInfo& info) {
  info.checkBeamSet(coords_p, shape(), name());
  imageInfo_p = info;
}

template <class T>
bool ImageInterface<T>::setImageInfo(const ImageInfo& info)
//
// Derived classes like PagedImage have to put this in the
// permanent table keywordSet
//
{
  setImageInfoMember(info);
  return true;
}

template <class T>
bool ImageInterface<T>::setMiscInfo(const RecordInterface& miscInfo)
//
// Derived classes like PagedImage have to put this in the
// permanent table keywordSet
//
{
  miscInfo_p = miscInfo;
  return true;
}

template <class T>
bool ImageInterface<T>::setUnits(const Unit& unit)
//
// Derived classes like PagedImage have to put this in the
// permanent table keywordSet
//
{
  unit_p = unit;
  return true;
}

template <class T>
bool ImageInterface<T>::toRecord(std::string& error, RecordInterface& outRec) {
  //
  // Save the current ImageInterface object to an output state record
  //
  Vector<int> shape = this->shape().asVector();
  outRec.define("shape", shape);
  //
  CoordinateSystem coordsys = coordinates();
  Record coordinateRecord;
  coordsys.save(coordinateRecord, "coordsys");
  outRec.defineRecord("coordsys", coordinateRecord, Record::Variable);
  //
  outRec.define("imagearray", this->get(), false);
  //
  Record imageInfoRecord;
  std::string errorString;
  imageInfo_p.toRecord(errorString, imageInfoRecord);
  outRec.defineRecord("imageinfo", imageInfoRecord, RecordInterface::Variable);
  error = std::string();
  return true;
}

template <class T>
bool ImageInterface<T>::fromRecord(std::string& error, const RecordInterface& inRec) {
  // Restore the current ImageInterface object from an input state record
  Vector<int> shape;
  inRec.get("shape", shape);
  IPosition shape2(shape);
  TiledShape newShape(shape2);
  resize(newShape);
  //
  const Record& coordinateRecord(inRec.asRecord("coordsys"));
  CoordinateSystem* pCSys = CoordinateSystem::restore(coordinateRecord, "coordsys");
  setCoordinateInfo(*pCSys);
  delete pCSys;
  // Convert from any type to the required type.
  Array<T> imageArray;
  inRec.toArray("imagearray", imageArray);
  this->put(imageArray);
  //
  Record imageInfoRecord(inRec.asRecord("imageinfo"));
  std::string errorString;
  imageInfo_p.fromRecord(errorString, imageInfoRecord);

  error = std::string();
  return true;
}

template <class T>
ImageAttrHandler& ImageInterface<T>::attrHandler(bool) {
  return itsBaseAttrHandler;
}

}  // namespace casacore

#endif
