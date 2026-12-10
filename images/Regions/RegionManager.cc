// # RegionManager.cc: framework independent class that provides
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

#include <casacore/images/Regions/RegionManager.h>

#include <casacore/casa/BasicSL/String.h>
#include <casacore/casa/Containers/Record.h>
#include <casacore/casa/Containers/Block.h>
#include <casacore/casa/Exceptions/Error.h>
#include <casacore/casa/Logging/LogIO.h>
#include <casacore/casa/Logging/LogFilter.h>
#include <casacore/casa/Logging/LogOrigin.h>
#include <casacore/casa/IO/AipsIO.h>
#include <casacore/casa/OS/File.h>

#include <casacore/casa/Quanta/Quantum.h>
#include <casacore/casa/Quanta/QuantumHolder.h>
#include <casacore/coordinates/Coordinates/DirectionCoordinate.h>
#include <casacore/coordinates/Coordinates/StokesCoordinate.h>
#include <casacore/lattices/LRegions/LCBox.h>
#include <casacore/lattices/LRegions/LCSlicer.h>
#include <casacore/lattices/LRegions/RegionType.h>
#include <casacore/images/Regions/ImageRegion.h>
#include <casacore/images/Regions/RegionHandlerTable.h>
#include <casacore/images/Regions/WCBox.h>
#include <casacore/images/Regions/WCComplement.h>
#include <casacore/images/Regions/WCConcatenation.h>
#include <casacore/images/Regions/WCDifference.h>
#include <casacore/images/Regions/WCEllipsoid.h>
#include <casacore/images/Regions/WCExtension.h>
#include <casacore/images/Regions/WCIntersection.h>
#include <casacore/images/Regions/WCLELMask.h>
#include <casacore/images/Regions/WCPolygon.h>
#include <casacore/images/Regions/WCUnion.h>
#include <casacore/images/Images/PagedImage.h>
#include <casacore/images/Images/SubImage.h>
#include <casacore/tables/Tables/TableRecord.h>
#include <casacore/tables/Tables/Table.h>
#include <casacore/casa/namespace.h>

#include <string>

namespace casacore {  // # name space casa begins

RegionManager::RegionManager() : itsCSys(nullptr) { itsLog = new LogIO(); }

RegionManager::RegionManager(const CoordinateSystem& csys) : itsCSys(new CoordinateSystem(csys)) {
  itsLog = new LogIO();
  // setcoordsys(csys);
}
RegionManager::~RegionManager() {
  if (itsLog != nullptr) delete itsLog;
}

/*************************************************************
 **  An assortment of little helper and set/get methods     **
 *************************************************************/

// Private method
std::string RegionManager::absreltype(const int absrelval) {
  *itsLog << LogOrigin("RegionManager", "absreltype");

  if (absrelval == RegionType::Abs)
    return std::string("abs");
  else if (absrelval == RegionType::RelRef)
    return std::string("relref");
  else if (absrelval == RegionType::RelCen)
    return std::string("relcen");
  //    else if(absrelval == RegionType::RelDir)
  // return String("reldir");

  *itsLog << LogIO::WARN << "absrelvalue " << absrelval << " is not valid" << LogIO::POST;
  return std::string("Unknown");
}

void RegionManager::setcoordsys(const CoordinateSystem& csys) {
  itsCSys.reset(new CoordinateSystem(csys));
}

const CoordinateSystem& RegionManager::getcoordsys() const {
  if (!itsCSys) {
    throw(AipsError("CoordinateSystem not set in RegionManager tool"));
  }
  return *itsCSys;
}

bool RegionManager::isPixelRegion(const ImageRegion& reg) { return reg.isLCRegion(); }

bool RegionManager::isWorldRegion(const ImageRegion& reg) { return reg.isWCRegion(); }

/*************************************************************
 **  Make BOX region routines                               **
 *************************************************************/

Record* RegionManager::box(const Vector<double>& blc, const Vector<double>& trc,
                           const Vector<double>& inc, const std::string& absrel, const bool frac,
                           const std::string& comment) {
  *itsLog << LogOrigin("RegionManager", "box");
  /*   if(blc.nelements() != trc.nelements())
    throw(AipsError("blc and trc do not have the shape"));
  if(inc.nelements() != trc.nelements())
    throw(AipsError("inc and trc do not have the shape"));
  */
  RegionType::AbsRelType leType = RegionType::absRelTypeFromString(absrel);
  LCSlicer muiSlicer(blc, trc, inc, frac, leType);
  muiSlicer.setComment(comment);

  Record* leRecord = new Record();
  leRecord->assign(muiSlicer.toRecord(std::string("")));

  return leRecord;
}

Record* RegionManager::box(const Vector<double>& blc, const Vector<double>& trc,
                           const Vector<int>& shape, const std::string& comment) {
  ThrowIf(blc.nelements() != trc.nelements(), "blc and trc do not have the same shape");
  IPosition latShape(shape);
  LCBox lcbox(blc, trc, latShape);

  // Note: LCBox is a LCRegionfixed -> LCRegionSingle -> LCRegion
  Record* leRecord = new Record();
  leRecord->assign(lcbox.toRecord(std::string("")));
  leRecord->define("comment", comment);
  return leRecord;
}

ImageRegion* RegionManager::wbox(const Vector<Quantity>& blc, const Vector<Quantity>& trc,
                                 const Vector<int>& pixelaxes, const CoordinateSystem& csys,
                                 const std::string& absrel) {
  *itsLog << LogOrigin("RegionManager", "wbox");
  RegionType::AbsRelType leType = RegionType::absRelTypeFromString(absrel);
  Vector<int> absRel(blc.nelements(), leType);
  WCBox worldbox;

  if (pixelaxes.nelements() > 0 && pixelaxes[0] < 0) {
    worldbox = WCBox(blc, trc, csys, absRel);
  } else {
    worldbox = WCBox(blc, trc, IPosition(pixelaxes), csys, absRel);
  }
  ImageRegion* leRegion = new ImageRegion(worldbox);
  return leRegion;
}

Record* RegionManager::wbox(const Vector<Quantity>& blc, const Vector<Quantity>& trc,
                            const Vector<int>& pixelaxes, const CoordinateSystem& csys,
                            const std::string& absrel, const std::string& comment) {
  setcoordsys(csys);
  return wbox(blc, trc, pixelaxes, absrel, comment);
}

Record* RegionManager::wbox(const Vector<Quantity>& blc, const Vector<Quantity>& trc,
                            const Vector<int>& pixelaxes, const std::string& absrel,
                            const std::string& comment) {
  if (!itsCSys) {
    ThrowCc("CoordinateSystem has not been set");
  }
  ImageRegion* leImReg = wbox(blc, trc, pixelaxes, *itsCSys, absrel);
  Record* leRecord = new Record();
  leRecord->assign(leImReg->toRecord(std::string("")));
  delete leImReg;
  leRecord->define("comment", comment);
  return leRecord;
}

void RegionManager::toQuantity(Quantity& out, const std::string& in) {
  std::string leString = in;
  QuantumHolder qh;
  if (const size_t pix_pos = leString.find("pix"); pix_pos != std::string::npos) {
    leString = leString.substr(0, pix_pos);
    double value = atof(leString.c_str());
    out = Quantity(value, "pix");
  } else {
    std::string error;
    if (!qh.fromString(error, leString)) {
      std::ostringstream oss;
      std::string err = "Error " + error + " In converting quantity " + leString;
      throw(AipsError(err));
    }
    out = qh.asQuantity();
  }
}
Record* RegionManager::wbox(const Vector<std::string>& blc, const Vector<std::string>& trc,
                            const Vector<int>& pixelaxes, const std::string& absrel,
                            const std::string& comment) {
  ThrowIf(!itsCSys, "Coordinate system has not been set");
  Vector<Quantity> losBlc(blc.nelements());
  Vector<Quantity> losTrc(trc.nelements());
  QuantumHolder qh;
  // Stokes is not known in Quantity
  int stInd = itsCSys->findCoordinate(Coordinate::STOKES);
  StokesCoordinate stCoord(Vector<int>(1, Stokes::I));
  int wSt = -1;
  if (stInd >= 0) {
    wSt = (itsCSys->worldAxes(stInd))[0];
    stCoord = itsCSys->stokesCoordinate(stInd);
  }
  for (int k = 0; k < blc.shape()(0); ++k) {
    if (k != wSt) {
      toQuantity(losBlc[k], blc[k]);
      toQuantity(losTrc[k], trc[k]);
    } else {
      // Stokes is not known in Quantity...have to convert them to pix
      int stpix = -1;
      if (blc[k].find("pix") != std::string::npos)
        toQuantity(losBlc[k], blc[k]);
      else if (stCoord.toPixel(stpix, Stokes::type(blc[k])))
        losBlc[k] = Quantity(stpix, "pix");
      stpix = -1;
      if (trc[k].find("pix") != std::string::npos)
        toQuantity(losTrc[k], trc[k]);
      else if (stCoord.toPixel(stpix, Stokes::type(trc[k])))
        losTrc[k] = Quantity(stpix, "pix");
    }
  }

  return wbox(losBlc, losTrc, pixelaxes, absrel, comment);
}

Record* RegionManager::wbox(const Vector<std::string>& blc, const Vector<std::string>& trc,
                            const Vector<int>& pixelaxes, const CoordinateSystem& csys,
                            const std::string& absrel, const std::string& comment) {
  setcoordsys(csys);
  return wbox(blc, trc, pixelaxes, absrel, comment);
}

/*************************************************************
 **  Make POLYGON routines                                  **
 *************************************************************/

ImageRegion* RegionManager::wpolygon(const Vector<Quantity>& x, const Vector<Quantity>& y,
                                     const Vector<int>& pixelaxes, const CoordinateSystem& csys,
                                     const std::string& absrel) {
  *itsLog << LogOrigin("RegionManager", "wpolygon");
  Vector<int> pixax = pixelaxes;
  if (pixax.nelements() > 0 && pixax[0] < 0) {
    pixax.resize(2);
    pixax(0) = 0;
    pixax(1) = 1;
  }

  if (y.nelements() != x.nelements())
    throw(AipsError("Y values of vertices not same length as the X values"));

  // Now lets convert everything to one unit in this instance the the pix unit
  unsigned int nvertices = y.nelements();
  Vector<double> leX(nvertices);
  Vector<double> leY(nvertices);
  std::string xUnit = csys.worldAxisUnits()[pixax[0]];
  std::string yUnit = csys.worldAxisUnits()[pixax[1]];
  //  Vector<Int> worldaxes(2);
  // worldaxes(0)=csys.pixelAxisToWorldAxis(pixax[0]);
  // worldaxes(1)=csys.pixelAxisToWorldAxis(pixax[1]);
  const DirectionCoordinate& dirCoor =
      csys.directionCoordinate(csys.findCoordinate(Coordinate::DIRECTION));
  Vector<double> world = csys.referenceValue();
  Vector<double> pixel(world.nelements());
  for (unsigned int k = 0; k < nvertices; ++k) {
    if (StringContains(x[k].getUnit(), "pix") && StringContains(y[k].getUnit(), "pix")) {
      Vector<double> lepix(2);
      lepix[0] = x[k].getValue();
      lepix[1] = y[k].getValue();
      Vector<double> lemonde(2);
      dirCoor.toWorld(lemonde, lepix);
      leX[k] = lemonde[0];
      leY[k] = lemonde[1];

    } else if ((StringContains(x[k].getUnit(), "pix") && !StringContains(y[k].getUnit(), "pix")) ||
               (!StringContains(x[k].getUnit(), "pix") && StringContains(y[k].getUnit(), "pix"))) {
      throw(AipsError("Cannot  handle cross units pix and non-pix together"));
    } else {
      leX[k] = x[k].getValue(xUnit);
      leY[k] = y[k].getValue(yUnit);
      /*	csys.toPixel(pixel, world);
      leX[k]=pixel[pixax[0]];
      leY[k]=pixel[pixax[1]];
      */
    }
  }
  Quantum<Vector<double>> elX(leX, xUnit);
  Quantum<Vector<double>> elY(leY, yUnit);

  RegionType::AbsRelType leType = RegionType::absRelTypeFromString(absrel);
  WCPolygon worldpoly(elX, elY, IPosition(pixax), csys, leType);
  ImageRegion* leRegion = new ImageRegion(worldpoly);
  return leRegion;
}
ImageRegion* RegionManager::wpolygon(const Vector<Quantity>& x, const Vector<Quantity>& y,
                                     const Vector<int>& pixelaxes, const std::string& absrel) {
  *itsLog << LogOrigin("RegionManager", "wpolygon");
  if (itsCSys) {
    return wpolygon(x, y, pixelaxes, *itsCSys, absrel);
  } else {
    throw(AipsError("CoordinateSystem not set in RegionManager tool"));
  }
  return nullptr;
}

ImageRegion* RegionManager::wellipse(const Quantity& xc, const Quantity& yc, const Quantity& a,
                                     const Quantity& b, const Quantity& pa,
                                     const unsigned int pixelAxis0, const unsigned int pixelAxis1,
                                     const CoordinateSystem& csys, const std::string& absrel) {
  RegionType::AbsRelType leType = RegionType::absRelTypeFromString(absrel);
  WCEllipsoid wellipse(xc, yc, a, b, pa, pixelAxis0, pixelAxis1, csys, leType);
  return new ImageRegion(wellipse);
}

ImageRegion* RegionManager::wellipse(const Quantity& xc, const Quantity& yc, const Quantity& a,
                                     const Quantity& b, const Quantity& pa,
                                     const unsigned int pixelAxis0, const unsigned int pixelAxis1,
                                     const std::string& absrel) const {
  *itsLog << LogOrigin("RegionManager", __FUNCTION__);
  if (!itsCSys) {
    throw(AipsError("CoordinateSystem not set in RegionManager tool"));
  }
  return wellipse(xc, yc, a, b, pa, pixelAxis0, pixelAxis1, *itsCSys, absrel);
}

ImageRegion* RegionManager::wsphere(const Vector<Quantity>& center, const Quantity& radius,
                                    const Vector<int>& pixelAxes, const CoordinateSystem& csys,
                                    const std::string& absrel

) {
  RegionType::AbsRelType leType = RegionType::absRelTypeFromString(absrel);
  WCEllipsoid wsphere(center, radius, pixelAxes, csys, leType);
  return new ImageRegion(wsphere);
}

ImageRegion* RegionManager::wsphere(const Vector<Quantity>& center, const Quantity& radius,
                                    const Vector<int>& pixelAxes, const std::string& absrel) const {
  *itsLog << LogOrigin("RegionManager", __FUNCTION__);
  if (!itsCSys) {
    throw(AipsError("CoordinateSystem not set in RegionManager tool"));
  }
  return wsphere(center, radius, pixelAxes, *itsCSys, absrel);
}

ImageRegion* RegionManager::wellipsoid(const Vector<Quantity>& center,
                                       const Vector<Quantity>& radii, const Vector<int>& pixelAxes,
                                       const CoordinateSystem& csys, const std::string& absrel) {
  RegionType::AbsRelType leType = RegionType::absRelTypeFromString(absrel);
  WCEllipsoid ellipsoid(center, radii, pixelAxes, csys, leType);
  return new ImageRegion(ellipsoid);
}

ImageRegion* RegionManager::wellipsoid(const Vector<Quantity>& center,
                                       const Vector<Quantity>& radii, const Vector<int>& pixelAxes,
                                       const std::string& absrel) const {
  *itsLog << LogOrigin("RegionManager", __FUNCTION__);
  if (!itsCSys) {
    throw(AipsError("CoordinateSystem not set in RegionManager tool"));
  }
  return wellipsoid(center, radii, pixelAxes, *itsCSys, absrel);
}

ImageRegion* RegionManager::wshell(const Vector<Quantity>& center,
                                   const Vector<Quantity>& innerRadii,
                                   const Vector<Quantity>& outerRadii, const Vector<int>& pixelAxes,
                                   const CoordinateSystem& csys, const std::string& absrel) {
  for (unsigned int i = 0; i < innerRadii.size(); i++) {
    if (innerRadii[i].getValue() > outerRadii[i].getValue(innerRadii[i].getUnit())) {
      throw AipsError("RegionManager::" + std::string(__FUNCTION__) + ": For radius " +
                      ValueToString(i) + " inner radius " + ValueToString(innerRadii[i]) +
                      " is greater than outer radius " + ValueToString(outerRadii[i]));
    }
  }
  RegionType::AbsRelType leType = RegionType::absRelTypeFromString(absrel);
  WCEllipsoid inner(center, innerRadii, pixelAxes, csys, leType);
  WCEllipsoid outer(center, outerRadii, pixelAxes, csys, leType);
  WCDifference shell(outer, inner);
  return new ImageRegion(shell);
}

ImageRegion* RegionManager::wshell(const Vector<Quantity>& center,
                                   const Vector<Quantity>& innerRadii,
                                   const Vector<Quantity>& outerRadii, const Vector<int>& pixelAxes,
                                   const std::string& absrel) const {
  *itsLog << LogOrigin("RegionManager", __FUNCTION__);
  if (!itsCSys) {
    throw(AipsError("CoordinateSystem not set in RegionManager tool"));
  }
  return wshell(center, innerRadii, outerRadii, pixelAxes, *itsCSys, absrel);
}

ImageRegion* RegionManager::wmask(const std::string& command) {
  WCLELMask wmask(command);
  return new ImageRegion(wmask);
}

/*************************************************************
 **  UNION routines                                  **
 *************************************************************/

ImageRegion* RegionManager::doUnion(const WCRegion& reg1, const WCRegion& reg2) {
  *itsLog << LogOrigin("RegionManager", std::string(__FUNCTION__) + "_1");
  ImageRegion imageReg1(reg1);
  ImageRegion imageReg2(reg2);
  return doUnion(imageReg1, imageReg2);
}

ImageRegion* RegionManager::doUnion(const Block<const WCRegion*>& regions) {
  *itsLog << LogOrigin("RegionManager", std::string(__FUNCTION__) + "_2");
  WCUnion leUnion(false, regions);
  ImageRegion* leReturn = new ImageRegion(leUnion);
  return leReturn;
}

ImageRegion* RegionManager::doUnion(const ImageRegion& reg1, const ImageRegion& reg2) const {
  *itsLog << LogOrigin("RegionManager", std::string(__FUNCTION__) + "_3");
  *itsLog << LogIO::DEBUGGING << "reg1 type " << reg1.isWCRegion() << " " << reg1.isLCRegion()
          << " " << reg1.isLCSlicer() << "\nreg2 type " << reg2.isWCRegion() << " "
          << reg2.isLCRegion() << " " << reg2.isLCSlicer() << LogIO::POST;

  WCUnion leUnion(reg1, reg2);
  ImageRegion* leReturn = new ImageRegion(leUnion);
  return leReturn;
}

/*************************************************************
 **  INTERSECTION routines                                  **
 *************************************************************/

ImageRegion* RegionManager::doIntersection(const WCRegion& reg1, const WCRegion& reg2) {
  ImageRegion imageReg1(reg1);
  ImageRegion imageReg2(reg2);
  return doIntersection(imageReg1, imageReg2);
}

ImageRegion* RegionManager::doIntersection(const Block<const WCRegion*>& regions) {
  WCIntersection leIntersect(false, regions);
  ImageRegion* leReturn = new ImageRegion(leIntersect);
  return leReturn;
}

ImageRegion* RegionManager::doIntersection(const ImageRegion& reg1, const ImageRegion& reg2) {
  *itsLog << LogOrigin("RegionManager", "doIntersection");
  *itsLog << LogIO::DEBUGGING << "reg1 type " << reg1.isWCRegion() << " " << reg1.isLCRegion()
          << " " << reg1.isLCSlicer() << "\nreg2 type " << reg2.isWCRegion() << " "
          << reg2.isLCRegion() << " " << reg2.isLCSlicer() << LogIO::POST;

  WCIntersection leIntersection(reg1, reg2);
  ImageRegion* leReturn = new ImageRegion(leIntersection);
  return leReturn;
}

/*************************************************************
 **  COMPLEMENT routines                                    **
 *************************************************************/

ImageRegion* RegionManager::doComplement(const WCRegion& reg) {
  *itsLog << LogOrigin("RegionManager", "doComplement");
  ImageRegion imageReg1(reg);
  return doComplement(imageReg1);
}

ImageRegion* RegionManager::doComplement(const Block<const WCRegion*>& regions) {
  *itsLog << LogOrigin("RegionManager", "doComplement");
  WCComplement leComplement(false, regions);
  ImageRegion* leReturn = new ImageRegion(leComplement);
  return leReturn;
}

ImageRegion* RegionManager::doComplement(const ImageRegion& reg1) {
  *itsLog << LogOrigin("RegionManager", "doComplement");
  *itsLog << LogIO::DEBUGGING << "reg1 type " << reg1.isWCRegion() << " " << reg1.isLCRegion()
          << " " << reg1.isLCSlicer() << LogIO::POST;

  WCComplement leComplement(reg1);
  ImageRegion* leReturn = new ImageRegion(leComplement);

  return leReturn;
}

/*************************************************************
 **  DIFFERENCE routines                                    **
 **  Note, that the we could add support for doing the      **
 **  difference of multiple regions since the support       **
 **  exists underneath.                                     **
 *************************************************************/

ImageRegion* RegionManager::doDifference(const WCRegion& reg1, const WCRegion& reg2) {
  ImageRegion imageReg1(reg1);
  ImageRegion imageReg2(reg2);
  return doDifference(imageReg1, imageReg2);
}

ImageRegion* RegionManager::doDifference(const Block<const WCRegion*>& regions) {
  WCDifference leDiff(false, regions);
  ImageRegion* leReturn = new ImageRegion(leDiff);
  return leReturn;
}

ImageRegion* RegionManager::doDifference(const ImageRegion& reg1, const ImageRegion& reg2) {
  *itsLog << LogOrigin("RegionManager", "doDifference");
  *itsLog << LogIO::DEBUGGING << "reg1 type " << reg1.isWCRegion() << " " << reg1.isLCRegion()
          << " " << reg1.isLCSlicer() << "\nreg2 type " << reg2.isWCRegion() << " "
          << reg2.isLCRegion() << " " << reg2.isLCSlicer() << LogIO::POST;

  WCDifference leDiff(reg1, reg2);
  ImageRegion* leReturn = new ImageRegion(leDiff);
  return leReturn;
}

/*************************************************************
 **  CONCAT a box to a region(s) routines                   **
 *************************************************************/

ImageRegion* RegionManager::doConcatenation(const WCRegion& region, const WCBox& box) {
  Block<const ImageRegion*> imageRegions(1);
  imageRegions[0] = new ImageRegion(region);
  TableRecord recordBox = box.toRecord("");
  return doConcatenation(imageRegions, recordBox);
}

ImageRegion* doConcatenation(const Block<const WCRegion*>& regions, const WCBox& box) {
  WCConcatenation leConcat(false, regions, box);
  ImageRegion* leReturn = new ImageRegion(leConcat);
  return leReturn;
}

ImageRegion* RegionManager::doConcatenation(const Block<const ImageRegion*>& regions,
                                            const TableRecord& box) {
  *itsLog << LogOrigin("RegionManager", "doConcatenation");

  for (unsigned int i = 0; regions.nelements(); i++)
    *itsLog << LogIO::DEBUGGING << "\nregion " << i
            << "'s type (WCRegion/LCRegion/LCSLicer): " << regions[i]->isWCRegion() << "/"
            << regions[i]->isLCRegion() << "/" << regions[i]->isLCSlicer() << LogIO::POST;

  const WCBox* lebox = WCBox::fromRecord(box, "");
  WCConcatenation leConcatenation(regions, *lebox);

  ImageRegion* leReturn = new ImageRegion(leConcatenation);
  return leReturn;
}

ImageRegion* RegionManager::doConcatenation(const Record& regions, const TableRecord& box) {
  *itsLog << LogOrigin("RegionManager", "doConcatenation");

  // Once we convert the region Record to Block of
  // ImageRegions then we just call one of the other
  // doConcatenation routines.

  if (regions.nfields() < 1)
    throw(AipsError(std::string("No regions have been supplied to concatenation")));

  Block<const ImageRegion*> imageRegions(regions.nfields());
  ImageRegion* reg = nullptr;
  TableRecord tblRec;
  for (unsigned int i = 0; i < (regions.nfields()); i++) {
    tblRec.assign(regions.asRecord(casacore::RecordFieldId(0)));
    reg = ImageRegion::fromRecord(tblRec, "");
    imageRegions[i] = reg;
  }

  // Convert the box table record to a WCBox
  const WCBox* lebox = WCBox::fromRecord(box, "");
  WCConcatenation leConcatenation(imageRegions, *lebox);

  ImageRegion* leReturn = new ImageRegion(leConcatenation);
  return leReturn;
}

/*************************************************************
 **  EXTEND region routines                                 **
 *************************************************************/

/*************************************************************
 ** Regions from file/table  routines                       **
 *************************************************************/

Record* RegionManager::readImageFile(std::string filepath, std::string regionname) {
  // open the file
  AipsIO ios(filepath, ByteIO::Old);

  // Read the file contents and convert it too an ImageRegion.
  // The commented out lines really should be used, but when
  // uncommented we get exceptions thrown.  For some reason
  // AipsIO finds a type of TableRecord, then a type of RecordDesc
  // this causes Exceptions to be thrown because the type we give
  // and the type found don't match.  This could be due to the way
  // the file is saved or some other quirk in AipsIO.
  TableRecord leTblRec;
  ImageRegion* leImReg;
  // ios.getstart( "TableRecord" );
  ios >> leTblRec;
  // ios.getend();

  if (regionname.length() > 0)
    leImReg = ImageRegion::fromRecord(leTblRec, regionname);
  else
    // TODO strip path part off and use just the tail of
    // the filename.
    leImReg = ImageRegion::fromRecord(leTblRec, filepath);
  // delete leTblRec;

  // Convert the ImageRegion to a Record
  Record* leRecord = new Record();
  leRecord->assign(leImReg->toRecord(std::string("")));
  delete leImReg;
  std::string comment = "Created from file: " + filepath;
  leRecord->define("comment", comment);

  return leRecord;
}

bool RegionManager::writeImageFile(const std::string& file, const std::string& regionname,
                                   const Record& regionRecord) {
  TableRecord regionTblRecord(regionRecord);
  ImageRegion* imageReg = ImageRegion::fromRecord(regionTblRecord, "");
  try {
    AipsIO oos(file, ByteIO::NewNoReplace);
    oos << imageReg->toRecord(regionname);
  } catch (...) {
    throw(AipsError(
        std::string("Could not create the region file.\n Please check pathname and directory \n") +
        std::string(" permissions and be sure the file \n does not already exist.")));
  }

  delete imageReg;
  return true;
}

std::string RegionManager::imageRegionToTable(const std::string& tabName, const ImageRegion& imreg,
                                         const std::string& regName, bool asmask) {
  tab_p = Table(tabName, Table::Update);
  RegionHandlerTable regtab(getTable, this);
  std::string newName = regName;
  bool retval = false;
  if (regtab.hasRegion(newName) || newName == "") newName = regtab.makeUniqueRegionName(regName, 0);
  if (asmask) {
    try {
      PagedImage<float> myimage(tabName);
      SubImage<float> subim(myimage, imreg, true);
      ImageRegion outreg = myimage.makeMask(newName, false, false);
      LCRegion& mask = outreg.asMask();
      LatticeRegion latReg = imreg.toLatticeRegion(myimage.coordinates(), myimage.shape());
      SubLattice<bool> subMask(mask, latReg, true);
      subMask.set(true);
      myimage.defineRegion(newName, mask, RegionHandler::Masks);
      retval = myimage.hasRegion(newName);
    } catch (std::exception& x) {
      throw(AipsError("Could not write mask in image " + tabName + " because " + x.what()));
    } catch (...) {
      throw(AipsError("Could not write mask in image " + tabName));
    }

  } else {
    retval = regtab.defineRegion(newName, imreg, RegionHandler::Regions);
  }
  tab_p.relinquishAutoLocks();
  tab_p = Table();

  if (retval)
    return newName;
  else
    return std::string("");
}
std::string RegionManager::recordToTable(const std::string& tabName, const RecordInterface& rec,
                                    const std::string& regName, bool asmask) {
  if (!Table::isWritable(tabName)) {
    *itsLog << LogIO::WARN << tabName << " is not valid or writeable table" << LogIO::POST;
    return std::string("");
  }
  TableRecord lerec(rec);
  ImageRegion* imreg = ImageRegion::fromRecord(lerec, "");
  std::string newName = imageRegionToTable(tabName, *imreg, regName, asmask);

  delete imreg;
  return newName;
}

Record* RegionManager::tableToRecord(const std::string& tabName, const std::string& regname) {
  if (!Table::isReadable(tabName)) {
    *itsLog << LogIO::WARN << tabName << " is not a valid or readable table" << LogIO::POST;
    return nullptr;
  }
  tab_p = Table(tabName, Table::Old);
  RegionHandlerTable regtab(getTable, this);
  if (!regtab.hasRegion(regname)) {
    *itsLog << LogIO::WARN << tabName << " does not have region " << regname << LogIO::POST;
    tab_p = Table();
    return nullptr;
  }
  ImageRegion* imreg = regtab.getRegion(regname, RegionHandler::Any, false);
  Record* leRecord = new Record();
  leRecord->assign(imreg->toRecord(std::string("")));
  delete imreg;
  tab_p.relinquishAutoLocks();
  tab_p = Table();
  return leRecord;
}

Vector<std::string> RegionManager::namesInTable(const std::string& tabName) {
  Vector<std::string> retval;
  if (!Table::isReadable(tabName)) {
    *itsLog << LogIO::WARN << tabName << " is not a valid or readable table" << LogIO::POST;
    return retval;
  }
  tab_p = Table(tabName, Table::Old);
  RegionHandlerTable regtab(getTable, this);
  retval = regtab.regionNames();
  tab_p.relinquishAutoLocks();
  tab_p = Table();
  return retval;
}

bool RegionManager::removeRegionInTable(const std::string& tabName, const std::string& regName) {
  bool retval;
  if (!Table::isWritable(tabName)) {
    *itsLog << LogIO::WARN << tabName << " is not a valid or writable table" << LogIO::POST;
    return false;
  }
  if (regName == "") {
    *itsLog << LogIO::WARN << "No region name given to remove...nothing done" << LogIO::POST;
    return false;
  }
  tab_p = Table(tabName, Table::Update);
  RegionHandlerTable regtab(getTable, this);
  if (!regtab.hasRegion(regName)) {
    *itsLog << LogIO::WARN << tabName << " does not have region " << regName << LogIO::POST;
    tab_p.relinquishAutoLocks();
    tab_p = Table();
    return false;
  }
  retval = regtab.removeRegion(regName, RegionHandler::Any, false);
  tab_p.relinquishAutoLocks();
  tab_p = Table();
  return retval;
}

Table& RegionManager::getTable(void* ptr, bool) {
  RegionManager* rg = static_cast<RegionManager*>(ptr);
  return rg->tab_p;
}

}  // namespace casacore
