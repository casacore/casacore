// # RegionHandler.cc: Base class for handling regions in an image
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

#include <casacore/images/Regions/RegionHandler.h>
#include <casacore/images/Regions/ImageRegion.h>
#include <casacore/lattices/Lattices/LatticeBase.h>
#include <casacore/lattices/Lattices/TiledShape.h>
#include <casacore/casa/Arrays/Vector.h>
#include <casacore/casa/Exceptions/Error.h>
#include <casacore/casa/sstream.h>

#include <string>

namespace casacore {  // # NAMESPACE CASACORE - BEGIN

RegionHandler::~RegionHandler() {}

RegionHandler* RegionHandler::clone() const { return new RegionHandler(*this); }

void RegionHandler::setObjectPtr(void*) {}

bool RegionHandler::canDefineRegion() const { return false; }

void RegionHandler::setDefaultMask(const std::string&) {
  throw AipsError(
      "RegionHandler::setDefaultMask"
      " cannot be used for this image type");
}

std::string RegionHandler::getDefaultMask() const { return ""; }

bool RegionHandler::defineRegion(const std::string&, const ImageRegion&, RegionHandler::GroupType,
                                 bool) {
  throw AipsError(
      "RegionHandler::defineRegion"
      " cannot be used for this image type");
}

bool RegionHandler::hasRegion(const std::string&, RegionHandler::GroupType) const { return false; }

bool RegionHandler::renameRegion(const std::string&, const std::string&, RegionHandler::GroupType,
                                 bool) {
  throw AipsError(
      "RegionHandler::renameRegion"
      " cannot be used for this image type");
  return false;
}

bool RegionHandler::removeRegion(const std::string&, RegionHandler::GroupType,
                                 bool throwIfUnknown) {
  if (throwIfUnknown) {
    throw AipsError(
        "RegionHandler::removeRegion"
        " cannot be used for this image type");
  }
  return false;
}

Vector<std::string> RegionHandler::regionNames(RegionHandler::GroupType) const {
  return Vector<std::string>();
}

ImageRegion* RegionHandler::getRegion(const std::string&, RegionHandler::GroupType,
                                      bool throwIfUnknown) const {
  if (throwIfUnknown) {
    throw AipsError(
        "RegionHandler::findRegionGroup"
        " cannot be used for this image type");
  }
  return nullptr;
}

ImageRegion RegionHandler::makeMask(const LatticeBase&, const std::string&) {
  throw(
      AipsError("RegionHandler::makeMask - "
                "cannot create mask for virtual image"));
  return ImageRegion();
}

std::string RegionHandler::makeUniqueRegionName(const std::string& rootName,
                                                unsigned int startNumber) const {
  while (true) {
    std::ostringstream oss;
    oss << startNumber;
    std::string name = rootName + oss.str();
    if (!hasRegion(name, RegionHandler::Any)) {
      return name;
    }
    startNumber++;
  }
  return std::string();
}

}  // namespace casacore
