// # LCDifference.h: Make the difference of 2 regions
// # Copyright (C) 1998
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

#ifndef LATTICES_LCDIFFERENCE_H
#define LATTICES_LCDIFFERENCE_H

// # Includes
#include <casacore/casa/aips.h>
#include <casacore/lattices/LRegions/LCRegionMulti.h>

#include <string>

namespace casacore {  // # NAMESPACE CASACORE - BEGIN

// <summary>
// Make the difference of 2 regions.
// </summary>

// <use visibility=export>

// <reviewed reviewer="" date="" tests="">
// </reviewed>

// <prerequisite>
//   <li> <linkto class=LCRegion>LCRegion</linkto>
// </prerequisite>

// <synopsis>
// The LCDifference class is a specialization of class
// <linkto class=LCRegion>LCRegion</linkto>.
// It makes it possible to "subtract" one region from
// another.  For example, imagine an overlapping box
// and circle.  The box - circle is the box with the
// chunk taken out of it where the circle overlaps.
// The circle - box is the circle with the chunk
// taken out of it where the box overlaps.
// <p>
// The center of the difference must be inside the lattice
// </synopsis>

// <example>
// <srcblock>
// </srcblock>
// </example>

// <todo asof="1997/11/11">
// </todo>

class LCDifference : public LCRegionMulti {
 public:
  LCDifference();

  // Construct the difference region1 - region2.
  LCDifference(const LCRegion& region1, const LCRegion& region2);

  // Construct from multiple regions given as a Block.
  // When <src>takeOver</src> is true, the destructor will delete the
  // given regions. Otherwise a copy of the regions is made.
  LCDifference(bool takeOver, const Block<const LCRegion*>& regions);

  // Copy constructor (copy semantics).
  LCDifference(const LCDifference& other);

  virtual ~LCDifference();

  // Assignment (copy semantics).
  LCDifference& operator=(const LCDifference& other);

  // Make a copy of the derived object.
  LCRegion* cloneRegion() const override;

  // Get the class name (to store in the record).
  static std::string className();

  // Get the region type.  Returns className()
  std::string type() const override;

  // Convert the (derived) object to a record.
  TableRecord toRecord(const std::string& tableName) const override;

  // Convert correct object from a record.
  static LCDifference* fromRecord(const TableRecord&, const std::string& tableName);

 protected:
  // Comparison
  bool equals(const LCRegion& other) const override;

  // Construct another LCRegion (for e.g. another lattice) by moving
  // this one. It recalculates the bounding box and mask.
  // A positive translation value indicates "to right".
  LCRegion* doTranslate(const Vector<float>& translateVector,
                        const IPosition& newLatticeShape) const override;

  // Do the actual getting of the mask.
  void multiGetSlice(Array<bool>& buffer, const Slicer& section) override;

 private:
  // Make the bounding box and determine the offsets.
  void defineBox();
};

}  // namespace casacore

#endif
