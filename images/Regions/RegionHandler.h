// # RegionHandler.h: Abstract base class for handling regions in images
// # Copyright (C) 2000,2001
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

#ifndef IMAGES_REGIONHANDLER_H
#define IMAGES_REGIONHANDLER_H

// # Includes
#include <casacore/casa/aips.h>
#include <casacore/casa/BasicSL/String.h>
#include <casacore/casa/Arrays/ArrayFwd.h>

#include <string>

namespace casacore {  // # NAMESPACE CASACORE - BEGIN

// # Forward Declarations
class Table;
class ImageRegion;
class LatticeBase;
class LCPagedMask;

// <summary>
// Base class for handling regions in images
// </summary>

// <use visibility=local>

// <reviewed reviewer="" date="" tests="tPagedImage2.cc" demos="">
// </reviewed>

// <prerequisite>
//   <li> <linkto class=PagedImage>PagedImage</linkto>
//   <li> <linkto class=ImageRegion>ImageRegion</linkto>
// </prerequisite>

// <synopsis>
// Persistent regions are stored as subrecords of the table keywords
// "regions" and "masks". The user can choose one of both keywords.
// Keyword "masks" is meant for true image masks, i.e. telling for
// each pixel if it is good or bad. Keyword "regions" is meant for
// true regions in an image.
// <p>
// This class handles defining, getting and removing such regions.
// It is used by class <linkto class=PagedImage>PagedImage</linkto>, but it can also
// be used by other code to handle regions in other tables.
// <p>
// Another function performed by this class for PagedImage is the
// definition of the default region to be used with an image.
// </synopsis>

// <example>
// </example>

// <motivation>
// This class has 2 purposes:
// <ol>
// <li> This untemplated code can be factored out from the templated
//      Image classes.
// <li> The functions can easily be used by other code.
// </ol>
// </motivation>

// # <todo asof="1999/02/16">
// # <li>
// # </todo>

class RegionHandler {
 public:
  virtual ~RegionHandler();

  // Define the possible group types (regions or masks).
  enum GroupType { Regions, Masks, Any };

  // Make a copy of the object.
  virtual RegionHandler* clone() const;

  // Set the object pointer (for RegionHandlerTable's callback).
  // Default implementation does nothing.
  virtual void setObjectPtr(void* objectPtr);

  // Can the class indeed define and handle regions?
  // The default implementation returns false.
  virtual bool canDefineRegion() const;

  // Set the default mask to the mask with the given name.
  // It constructs a ImageRegion object for the new default mask.
  // If the table is writable, the setting is persistent by writing
  // the name as a keyword.
  // If the given maskName is the empty string, the default mask is unset.
  virtual void setDefaultMask(const std::string& maskName);

  // Get the name of the default mask.
  // An empty string is returned if no default mask.
  virtual std::string getDefaultMask() const;

  // Define a region belonging to the table.
  // The group type determines if it stored as a region or mask.
  // If overwrite=False, an exception will be thrown if the region
  // already exists in the "regions" or "masks" keyword.
  // Otherwise the region will be removed first.
  // <br>A false status is returned if the table is not writable
  virtual bool defineRegion(const std::string& name, const ImageRegion& region, RegionHandler::GroupType,
                            bool overwrite = false);

  // Does the table have a region with the given name?
  virtual bool hasRegion(const std::string& name, RegionHandler::GroupType = RegionHandler::Any) const;

  // Get a region belonging to the table.
  // A zero pointer is returned if the region does not exist.
  // The caller has to delete the <src>ImageRegion</src> object created.
  // <br>No exception is thrown if the region does not exist.
  virtual ImageRegion* getRegion(const std::string& name, RegionHandler::GroupType = Any,
                                 bool throwIfUnknown = true) const;

  // Rename a region.
  // If a region with the new name already exists, it is deleted or
  // an exception is thrown (depending on <src>overwrite</src>).
  // The region name is looked up in the given group(s).
  // <br>An exception is thrown if the old region name does not exist.
  virtual bool renameRegion(const std::string& newName, const std::string& oldName,
                            RegionHandler::GroupType = Any, bool overwrite = false);

  // Remove a region belonging to the table.
  // <br>Optionally an exception is thrown if the region does not exist.
  // <br>A false status is returned if the table is not writable
  virtual bool removeRegion(const std::string& name, RegionHandler::GroupType = Any,
                            bool throwIfUnknown = true);

  // Get the names of all regions/masks.
  virtual Vector<std::string> regionNames(RegionHandler::GroupType = Any) const;

  // Make a unique region name from the given root name, thus make it such
  // that the name is not already in use for a region or mask.
  // The root name is returned if it is already unique.
  // Otherwise a number is appended to the root name to make it unique.
  // The number starts at the given number and is incremented until the name
  // is unique.
  std::string makeUniqueRegionName(const std::string& rootName, unsigned int startNumber = 1) const;

  // Make a mask for a lattice (e.g. a PagedImage or TempImage).
  // It creates it with the shape and tile shape of the lattice.
  virtual ImageRegion makeMask(const LatticeBase& lattice, const std::string& name);
};

}  // namespace casacore

#endif
