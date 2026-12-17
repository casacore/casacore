// # RegionManager.h: framework independent class that provides
// # functionality to tool of same name
// # Copyright (C) 2007
// # Associated Universities, Inc. Washington DC, USA.
// #
// # This program is free software; you can redistribute it and/or modify it
// # under the terms of the GNU General Public License as published by the Free
// # Software Foundation; either version 2 of the License, or (at your option)
// # any later version.
// #
// # This program is distributed in the hope that it will be useful, but WITHOUT
// # ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or
// # FITNESS FOR A PARTICULAR PURPOSE.  See the GNU General Public License for
// # more details.
// #
// # You should have received a copy of the GNU General Public License along
// # with this program; if not, write to the Free Software Foundation, Inc.,
// # 675 Massachusetts Ave, Cambridge, MA 02139, USA.
// #
// # Correspondence concerning AIPS++ should be addressed as follows:
// #        Internet email: casa-feedback@nrao.edu.
// #        Postal address: AIPS++ Project Office
// #                        National Radio Astronomy Observatory
// #                        520 Edgemont Road
// #                        Charlottesville, VA 22903-2475 USA

#ifndef IMAGES_REGIONMANAGER_H
#define IMAGES_REGIONMANAGER_H

#include <casacore/casa/aips.h>
#include <casacore/casa/Quanta/Quantum.h>
#include <casacore/coordinates/Coordinates/CoordinateSystem.h>
#include <casacore/lattices/LRegions/RegionType.h>
#include <casacore/tables/Tables/Table.h>
#include <casacore/casa/Arrays/ArrayFwd.h>

#include <string>

namespace casacore {

/**
 * image component class
 *
 * This is a casa based class to provide the funtionality to the
 * RegionManager Tool
 *
 * @author
 * @version
 **/
class LogIO;
class Record;
class WCRegion;
class WCBox;
class ImageRegion;

class RegionManager {
 public:
  // blank constructor
  RegionManager();
  RegionManager(const CoordinateSystem& csys);
  virtual ~RegionManager();
  std::string absreltype(const int absrelval = 0);

  // Some little but useful tidbits.
  static bool isPixelRegion(const ImageRegion& reg);
  static bool isWorldRegion(const ImageRegion& reg);
  void setcoordsys(const CoordinateSystem& csys);
  const CoordinateSystem& getcoordsys() const;

  // LCSlicer box
  Record* box(const Vector<double>& blc, const Vector<double>& trc, const Vector<double>& inc,
              const std::string& absrel, const bool frac, const std::string& comment = "");
  // LCBox box
  static Record* box(const Vector<double>& blc, const Vector<double>& trc, const Vector<int>& shape,
                     const std::string& comment = "");
  Record* wbox(const Vector<Quantity>& blc, const Vector<Quantity>& trc,
               const Vector<int>& pixelaxes, const CoordinateSystem& csys,
               const std::string& absrel, const std::string& comment);
  Record* wbox(const Vector<std::string>& blc, const Vector<std::string>& trc,
               const Vector<int>& pixelaxes, const CoordinateSystem& csys,
               const std::string& absrel, const std::string& comment);
  Record* wbox(const Vector<Quantity>& blc, const Vector<Quantity>& trc,
               const Vector<int>& pixelaxes, const std::string& absrel, const std::string& comment);
  Record* wbox(const Vector<std::string>& blc, const Vector<std::string>& trc,
               const Vector<int>& pixelaxes, const std::string& absrel, const std::string& comment);
  ImageRegion* wbox(const Vector<Quantity>& blc, const Vector<Quantity>& trc,
                    const Vector<int>& pixelaxes, const CoordinateSystem& csys,
                    const std::string& absrel = "abs");
  // Wpolygon with coordsys and if pixelaxes[0] is -1 then its assumed
  // to be 0,1,...
  ImageRegion* wpolygon(const Vector<Quantity>& x, const Vector<Quantity>& y,
                        const Vector<int>& pixelaxes, const CoordinateSystem& csys,
                        const std::string& absrel);
  // wpolygon version without csys...throws an exception if
  // setcoordsys is not run
  ImageRegion* wpolygon(const Vector<Quantity>& x, const Vector<Quantity>& y,
                        const Vector<int>& pixelaxes, const std::string& absrel);

  static ImageRegion* wellipse(const Quantity& xc, const Quantity& yc, const Quantity& a,
                               const Quantity& b, const Quantity& pa, const unsigned int pixelAxis0,
                               const unsigned int pixelAxis1, const CoordinateSystem& csys,
                               const std::string& absrel);

  // wellipse version without csys...throws an exception if
  // setcoordsys is not run
  ImageRegion* wellipse(const Quantity& xc, const Quantity& yc, const Quantity& a,
                        const Quantity& b, const Quantity& pa, const unsigned int pixelAxis0,
                        const unsigned int pixelAxis1, const std::string& absrel) const;

  static ImageRegion* wsphere(const Vector<Quantity>& center, const Quantity& radius,
                              const Vector<int>& pixelaxes, const CoordinateSystem& csys,
                              const std::string& absrel);
  // wsphere version without csys...throws an exception if
  // setcoordsys is not run
  ImageRegion* wsphere(const Vector<Quantity>& center, const Quantity& radius,
                       const Vector<int>& pixelaxes, const std::string& absrel) const;

  static ImageRegion* wellipsoid(const Vector<Quantity>& center, const Vector<Quantity>& radii,
                                 const Vector<int>& pixelaxes, const CoordinateSystem& csys,
                                 const std::string& absrel);

  ImageRegion* wellipsoid(const Vector<Quantity>& center, const Vector<Quantity>& radii,
                          const Vector<int>& pixelaxes, const std::string& absrel) const;

  static ImageRegion* wshell(const Vector<Quantity>& center, const Vector<Quantity>& innerRadii,
                             const Vector<Quantity>& outerRadii, const Vector<int>& pixelaxes,
                             const CoordinateSystem& csys, const std::string& absrel);

  ImageRegion* wshell(const Vector<Quantity>& center, const Vector<Quantity>& innerRadii,
                      const Vector<Quantity>& outerRadii, const Vector<int>& pixelaxes,
                      const std::string& absrel) const;

  static ImageRegion* wmask(const std::string& command);

  /**************************************************************
   ** Routines for combining regions                           **
   **                                                          **
   ** Note: Many of the WCXxx classes which are used to do the **
   **       work can take multiple regions at once, why not    **
   **       accept a ptr block of Image Regions then?          **
   **************************************************************/

  // Various versions of creating a complement region
  ImageRegion* doComplement(const WCRegion& reg1);
  ImageRegion* doComplement(const Block<const WCRegion*>& reg1);
  ImageRegion* doComplement(const ImageRegion& reg1);

  // Various versions of concatenating a region onto another.
  ImageRegion* doConcatenation(const WCRegion& region, const WCBox& box);
  ImageRegion* doconcatenation(const Block<const WCRegion*>& regions, const WCBox& box);
  ImageRegion* doConcatenation(const Block<const ImageRegion*>& regions, const TableRecord& box);
  ImageRegion* doConcatenation(const Record& regions, const TableRecord& box);

  // Various versions of handling the difference of regions
  ImageRegion* doDifference(const WCRegion& reg1, const WCRegion& reg2);
  ImageRegion* doDifference(const Block<const WCRegion*>& reg1);
  ImageRegion* doDifference(const ImageRegion& reg1, const ImageRegion& reg2);

  // Different versions of intersecting regions
  ImageRegion* doIntersection(const WCRegion& reg1, const WCRegion& reg2);
  ImageRegion* doIntersection(const Block<const WCRegion*>& reg1);
  ImageRegion* doIntersection(const ImageRegion& reg1, const ImageRegion& reg2);

  // Different versions of unioning regions
  ImageRegion* doUnion(const WCRegion& reg1, const WCRegion& reg2);
  ImageRegion* doUnion(const Block<const WCRegion*>& reg1);
  ImageRegion* doUnion(const ImageRegion& reg1, const ImageRegion& reg2) const;

  /**************************************************************
   ** Routines for reading/writing regions                     **
   **************************************************************/

  // Reading of a file containing an ImageRegion in the AipsIO format dump
  static Record* readImageFile(std::string filename, std::string regionname);
  // Writing a file of the AipsIO dump of the record representation of the region
  static bool writeImageFile(const std::string& file, const std::string& regionname,
                             const Record& regionRecord);

  // save region into a table (image, blank table or any other such)
  std::string imageRegionToTable(const std::string& tabName, const ImageRegion& imreg,
                                 const std::string& regName, bool asmask = false);

  std::string recordToTable(const std::string& tabName, const RecordInterface& rec,
                            const std::string& regName = "", bool asmask = false);
  // recover region from table
  Record* tableToRecord(const std::string& tabName, const std::string& regname);

  // names of regions in table
  Vector<std::string> namesInTable(const std::string& tabName);

  // Remove a region from table...refuse is regionname is ""
  bool removeRegionInTable(const std::string& tabName, const std::string& regName);

 protected:
  inline LogIO* _getLog() const { return itsLog; }

 private:
  LogIO* itsLog;
  std::unique_ptr<CoordinateSystem> itsCSys;
  // Function to return the internal Table object to the RegionHandler.
  static Table& getTable(void* ptr, bool writable);
  // Convert a string to Quantity
  void toQuantity(Quantity& out, const std::string& in);
  Table tab_p;
};

}  // namespace casacore
#endif
