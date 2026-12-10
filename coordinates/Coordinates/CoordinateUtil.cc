// # CoordinateUtil.cc:
// # Copyright (C) 1996,1997,1998,1999,2000,2001,2002,2003,2004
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

#include <casacore/coordinates/Coordinates/CoordinateUtil.h>
#include <casacore/coordinates/Coordinates/CoordinateSystem.h>
#include <casacore/coordinates/Coordinates/DirectionCoordinate.h>
#include <casacore/coordinates/Coordinates/LinearCoordinate.h>
#include <casacore/coordinates/Coordinates/Projection.h>
#include <casacore/coordinates/Coordinates/SpectralCoordinate.h>
#include <casacore/coordinates/Coordinates/StokesCoordinate.h>
#include <casacore/coordinates/Coordinates/TabularCoordinate.h>
#include <casacore/casa/Arrays/ArrayLogical.h>
#include <casacore/casa/Arrays/Matrix.h>
#include <casacore/casa/Arrays/Vector.h>
#include <casacore/casa/Exceptions/Error.h>
#include <casacore/casa/BasicMath/Math.h>
#include <casacore/measures/Measures/MDirection.h>
#include <casacore/measures/Measures/MDoppler.h>
#include <casacore/measures/Measures/MFrequency.h>
#include <casacore/measures/Measures/MEpoch.h>
#include <casacore/measures/Measures/MPosition.h>
#include <casacore/measures/Measures/MCDirection.h>
#include <casacore/measures/Measures/MCDoppler.h>
#include <casacore/measures/Measures/MCFrequency.h>
#include <casacore/measures/Measures/MCEpoch.h>
#include <casacore/measures/Measures/MCPosition.h>
#include <casacore/measures/Measures/MeasTable.h>
#include <casacore/measures/Measures/MeasConvert.h>
#include <casacore/casa/Quanta/MVEpoch.h>
#include <casacore/casa/Quanta/MVDirection.h>
#include <casacore/casa/Quanta/MVPosition.h>
#include <casacore/casa/Logging/LogIO.h>
#include <casacore/casa/OS/Time.h>
#include <casacore/casa/Quanta/Unit.h>
#include <casacore/casa/Quanta/QC.h>
#include <casacore/casa/Quanta/MVTime.h>
#include <casacore/casa/Quanta/MVEpoch.h>
#include <casacore/casa/Utilities/Assert.h>
#include <casacore/casa/Utilities/GenSort.h>
#include <casacore/casa/BasicSL/String.h>

#include <casacore/casa/sstream.h>

#include <string>

namespace casacore {  // begin namespace casa

void CoordinateUtil::addDirAxes(CoordinateSystem& coords) {
  Matrix<double> xform(2, 2);
  xform = 0.0;
  xform.diagonal() = 1.0;
  DirectionCoordinate dirAxes(MDirection::J2000, Projection(Projection::SIN), 0.0,
                              0.0,       // Ref is at RA = 0, Dec = 0
                              1.0, 1.0,  // The increment is overwritten below
                              xform,     // Rotation matrix
                              0.0, 0.0,  // Ref pixel is 0,0
                              999.0, 999.0);
  // reset the increment to 1 minute of arc on both axes
  Vector<std::string> units(2);
  units = std::string("'");
  Vector<double> inc(2);
  inc(0) = -1.0;
  inc(1) = 1.0;
  dirAxes.setWorldAxisUnits(units);
  AlwaysAssert(dirAxes.setIncrement(inc) == true, AipsError);
  // Add the direction coordinates to the system.
  coords.addCoordinate(dirAxes);
}
void CoordinateUtil::addIQUVAxis(CoordinateSystem& coords) {
  Vector<int> pols(4);
  pols(0) = Stokes::I;
  pols(1) = Stokes::Q;
  pols(2) = Stokes::U;
  pols(3) = Stokes::V;
  StokesCoordinate polAxis(pols);
  // Add the stokes coordinates to the system.
  coords.addCoordinate(polAxis);
}
void CoordinateUtil::addIAxis(CoordinateSystem& coords) {
  Vector<int> pols(1);
  pols(0) = Stokes::I;
  StokesCoordinate polAxis(pols);
  // Add the stokes coordinates to the system.
  coords.addCoordinate(polAxis);
}

bool CoordinateUtil::addStokesAxis(CoordinateSystem& coords, unsigned int shape) {
  if (shape < 1 || shape > 4) return false;
  //
  Vector<int> which;
  if (shape == 1) {
    which.resize(1);
    which(0) = Stokes::I;
  } else if (shape == 2) {
    which.resize(2);
    which(0) = Stokes::I;
    which(1) = Stokes::Q;
  } else if (shape == 3) {
    which.resize(3);
    which(0) = Stokes::I;
    which(1) = Stokes::Q;
    which(2) = Stokes::U;
  } else if (shape == 4) {
    which.resize(4);
    which(0) = Stokes::I;
    which(1) = Stokes::Q;
    which(2) = Stokes::U;
    which(3) = Stokes::V;
  }
  StokesCoordinate sc(which);
  coords.addCoordinate(sc);
  return true;
}

void CoordinateUtil::addFreqAxis(CoordinateSystem& coords) {
  SpectralCoordinate freqAxis(MFrequency::LSRK,                // Local standard of rest
                              1415E6,                          // ref. freq. = 1415MHz
                              1E3,                             // 1 kHz bandwidth/channel
                              0.0,                             // channel 0 is the ref.
                              QC::HI().getValue(Unit("Hz")));  // HI
  coords.addCoordinate(freqAxis);
}

void CoordinateUtil::addLinearAxes(CoordinateSystem& coords, const Vector<std::string>& names,
                                   const IPosition& shape) {
  const unsigned int n = names.nelements();
  //
  Vector<std::string> units(n);
  Vector<double> refVal(n);
  Vector<double> refPix(n);
  Vector<double> inc(n);
  //
  for (unsigned int i = 0; i < n; i++) {
    refVal(i) = 0.0;
    inc(i) = 1.0;
    if (shape.nelements() == n) {
      refPix(i) = double(int((shape(i) + 1) / 2));
    } else {
      refPix(i) = 0.0;
    }
    units(i) = std::string("km");
  }
  Matrix<double> pc(n, n);
  pc = 0.0;
  pc.diagonal() = 1.0;
  //
  LinearCoordinate lc(names, units, refVal, inc, pc, refPix);
  coords.addCoordinate(lc);
}

CoordinateSystem CoordinateUtil::defaultCoords2D() {
  CoordinateSystem coords;
  CoordinateUtil::addDirAxes(coords);
  return coords;
}
CoordinateSystem CoordinateUtil::defaultCoords3D() {
  CoordinateSystem coords;
  CoordinateUtil::addDirAxes(coords);
  CoordinateUtil::addFreqAxis(coords);
  return coords;
}
CoordinateSystem CoordinateUtil::defaultCoords4D() {
  CoordinateSystem coords;
  CoordinateUtil::addDirAxes(coords);
  CoordinateUtil::addIQUVAxis(coords);
  CoordinateUtil::addFreqAxis(coords);
  return coords;
}

CoordinateSystem CoordinateUtil::defaultCoords(unsigned int dims) {
  switch (dims) {
    case 2:
      return CoordinateUtil::defaultCoords2D();
    case 3:
      return CoordinateUtil::defaultCoords3D();
    case 4:
      return CoordinateUtil::defaultCoords4D();
    default:
      throw(
          AipsError("defaultCoords() - cannot create cordinates except "
                    "for a 2, 3 or 4-dimensional image"));
      // The following line is just to suppress a compiler warning that this
      // function does not always return a CoordinateSystem. It is never
      // executed.
      return CoordinateUtil::defaultCoords2D();
  }
}

unsigned int CoordinateUtil::addAxes(CoordinateSystem& csys, bool direction, bool spectral,
                                     const std::string& stokes, bool linear, bool tabular, bool silent) {
  unsigned int nExtra = 0;
  if (direction) {
    if (!csys.hasDirectionCoordinate()) {
      addDirAxes(csys);
      nExtra += 2;
    } else if (!silent) {
      throw AipsError("Image already contains a DirectionCoordinate");
    }
  }
  if (spectral) {
    if (!csys.hasSpectralAxis()) {
      addFreqAxis(csys);
      nExtra++;
    } else if (!silent) {
      throw AipsError("Image already contains a SpectralCoordinate");
    }
  }
  if (!stokes.empty()) {
    if (!csys.hasPolarizationCoordinate()) {
      Vector<int> which(1);
      std::string tmp = upcase(stokes);
      which(0) = Stokes::type(tmp);
      StokesCoordinate sc(which);
      csys.addCoordinate(sc);
      nExtra++;
    } else if (!silent) {
      throw AipsError("Image already contains a StokesCoordinate");
    }
  }
  if (linear) {
    if (!csys.hasLinearCoordinate()) {
      Vector<std::string> names(1);
      Vector<std::string> units(1);
      Vector<double> refVal(1);
      Vector<double> refPix(1);
      Vector<double> incr(1);
      names(0) = "Axis1";
      units(0) = "km";
      refVal(0) = 0.0;
      refPix(0) = 0.0;
      incr(0) = 1.0;
      Matrix<double> pc(1, 1);
      pc.set(0.0);
      pc.diagonal() = 1.0;
      LinearCoordinate lc(names, units, refVal, incr, pc, refPix);
      csys.addCoordinate(lc);
      nExtra++;
    } else if (!silent) {
      throw AipsError("Image already contains a LinearCoordinate");
    }
  }
  if (tabular) {
    int afterCoord = -1;
    int iC = csys.findCoordinate(Coordinate::TABULAR, afterCoord);
    if (iC < 0) {
      TabularCoordinate tc;
      csys.addCoordinate(tc);
      nExtra++;
    } else if (!silent) {
      throw AipsError("Image already contains a TabularCoordinate");
    }
  }
  ThrowIf(nExtra == 0 && !silent, "No degenerate axes specified");
  return nExtra;
}

int CoordinateUtil::findSpectralAxis(const CoordinateSystem& coords) {
  const int coordinate = coords.findCoordinate(Coordinate::SPECTRAL);
  if (coordinate < 0) return coordinate;
  //
  AlwaysAssert(coords.findCoordinate(Coordinate::SPECTRAL, coordinate) == -1, AipsError);
  const Vector<int> pixelAxes = coords.pixelAxes(coordinate);
  AlwaysAssert(pixelAxes.nelements() == 1, AipsError);
  return pixelAxes(0);
}

void CoordinateUtil::findSpectralAxis(int& pixelAxis, int& worldAxis, int& coordinate,
                                      const CoordinateSystem& coords) {
  pixelAxis = -1;
  worldAxis = -1;
  coordinate = coords.findCoordinate(Coordinate::SPECTRAL);
  if (coordinate < 0) return;
  //
  AlwaysAssert(coords.findCoordinate(Coordinate::SPECTRAL, coordinate) == -1, AipsError);
  //
  const Vector<int> pixelAxes = coords.pixelAxes(coordinate);
  AlwaysAssert(pixelAxes.nelements() == 1, AipsError);
  pixelAxis = pixelAxes(0);
  //
  const Vector<int> worldAxes = coords.worldAxes(coordinate);
  AlwaysAssert(worldAxes.nelements() == 1, AipsError);
  worldAxis = worldAxes(0);
  //
  return;
}

Vector<int> CoordinateUtil::findDirectionAxes(const CoordinateSystem& coords) {
  const int coordinate = coords.findCoordinate(Coordinate::DIRECTION);
  Vector<int> retVal;
  if (coordinate < 0) return retVal;
  //
  AlwaysAssert(coords.findCoordinate(Coordinate::DIRECTION, coordinate) == -1, AipsError);
  retVal = coords.pixelAxes(coordinate);
  return retVal;
}

void CoordinateUtil::findDirectionAxes(Vector<int>& pixelAxes, Vector<int>& worldAxes,
                                       int& coordinate, const CoordinateSystem& coords) {
  pixelAxes.resize(0);
  worldAxes.resize(0);
  coordinate = coords.findCoordinate(Coordinate::DIRECTION);
  if (coordinate < 0) return;
  //
  AlwaysAssert(coords.findCoordinate(Coordinate::DIRECTION, coordinate) == -1, AipsError);
  //
  pixelAxes = coords.pixelAxes(coordinate);
  AlwaysAssert(pixelAxes.nelements() == 2, AipsError);
  //
  worldAxes = coords.worldAxes(coordinate);
  AlwaysAssert(worldAxes.nelements() == 2, AipsError);
  //
  return;
}

int CoordinateUtil::findStokesAxis(Vector<Stokes::StokesTypes>& whichPols,
                                   const CoordinateSystem& coords) {
  const int coordinate = coords.findCoordinate(Coordinate::STOKES);
  if (coordinate < 0) {
    whichPols.resize(1);
    whichPols(0) = Stokes::I;
    return coordinate;
  }
  AlwaysAssert(coords.findCoordinate(Coordinate::STOKES, coordinate) == -1, AipsError);
  const Vector<int> pixelAxes = coords.pixelAxes(coordinate);
  AlwaysAssert(pixelAxes.nelements() == 1, AipsError);
  const StokesCoordinate& polCoord = coords.stokesCoordinate(coordinate);
  const Vector<int> polsAsInts = polCoord.stokes();
  const unsigned int nStokes = polsAsInts.nelements();
  whichPols.resize(nStokes);
  for (unsigned int i = 0; i < nStokes; i++) {
    whichPols(i) = (Stokes::StokesTypes)polsAsInts(i);
  }
  return pixelAxes(0);
}

void CoordinateUtil::findStokesAxis(int& pixelAxis, int& worldAxis, int& coordinate,
                                    const CoordinateSystem& coords) {
  pixelAxis = -1;
  worldAxis = -1;
  coordinate = coords.findCoordinate(Coordinate::STOKES);
  if (coordinate < 0) return;
  //
  AlwaysAssert(coords.findCoordinate(Coordinate::STOKES, coordinate) == -1, AipsError);
  //
  const Vector<int> pixelAxes = coords.pixelAxes(coordinate);
  AlwaysAssert(pixelAxes.nelements() == 1, AipsError);
  pixelAxis = pixelAxes(0);
  //
  const Vector<int> worldAxes = coords.worldAxes(coordinate);
  AlwaysAssert(worldAxes.nelements() == 1, AipsError);
  worldAxis = worldAxes(0);
  //
  return;
}

bool CoordinateUtil::removeAxes(CoordinateSystem& csys, Vector<double>& worldReplacement,
                                const Vector<int>& worldAxes, const bool removeThem)
//
// Remove all the world axes and associated pixel axes
// derived from the given list (a list to keep or remove)
// of world axes.
// This is awkward because as soon as you remove an
// axis, they all shuffle down one !  The replacement values
// are optional.  If these vectors are the wrong length,
// (e.g. 0), the reference pixels/values are used.  The used
// values are returned.
//
{
  // Bug out if nothing to do

  if (worldAxes.nelements() == 0) return true;

  // Make sure the world axes are valid

  unsigned int i, j;
  for (i = 0; i < worldAxes.nelements(); i++) {
    if (worldAxes(i) >= int(csys.nWorldAxes())) return false;
  }

  // Make a list of the axes to remove in ascending order
  // with no duplicates

  Vector<int> remove(csys.nWorldAxes());
  if (removeThem) {
    remove.resize(worldAxes.nelements());
    remove = worldAxes;
    GenSort<int>::sort(remove, Sort::Ascending, Sort::NoDuplicates);
  } else {
    for (i = 0, j = 0; i < csys.nWorldAxes(); i++) {
      if (!anyEQ(worldAxes, int(i))) remove(j++) = i;
    }
    remove.resize(j, true);
  }
  const unsigned int nRemove = remove.nelements();
  if (nRemove == 0) return true;

  // Set the replacement values for the removal world axes
  // if the user didn't give any or got it wrong

  if (worldReplacement.nelements() != nRemove) {
    worldReplacement.resize(nRemove);
    for (unsigned int i = 0; i < nRemove; i++) {
      worldReplacement(i) = csys.referenceValue()(remove(i));
    }
  }

  // Now for each world axis in the list, get rid of the world and associated
  // pixel axis

  for (int k = (nRemove - 1); k >= 0; k--) {
    if (!csys.removeWorldAxis(remove(k), worldReplacement(k))) return false;
  }
  return true;
}

bool CoordinateUtil::removePixelAxes(CoordinateSystem& csys, Vector<double>& pixelReplacement,
                                     const Vector<int>& pixelAxes, const bool removeThem) {
  // Bug out if nothing to do

  if (pixelAxes.nelements() == 0) return true;

  // Make sure the pixel axes are valid

  unsigned int i, j;
  for (i = 0; i < pixelAxes.nelements(); i++) {
    if (pixelAxes(i) >= int(csys.nPixelAxes())) return false;
  }

  // Make a list of the axes to remove in ascending order
  // with no duplicates

  Vector<int> remove(csys.nPixelAxes());
  if (removeThem) {
    remove.resize(pixelAxes.nelements());
    remove = pixelAxes;
    GenSort<int>::sort(remove, Sort::Ascending, Sort::NoDuplicates);
  } else {
    for (i = 0, j = 0; i < csys.nPixelAxes(); i++) {
      if (!anyEQ(pixelAxes, int(i))) remove(j++) = i;
    }
    remove.resize(j, true);
  }
  const unsigned int nRemove = remove.nelements();
  if (nRemove == 0) return true;

  // Set the replacement values for the removed pixel axes
  // if the user didn't give any or got it wrong

  if (pixelReplacement.nelements() != nRemove) {
    pixelReplacement.resize(nRemove);
    for (i = 0; i < nRemove; i++) {
      pixelReplacement(i) = csys.referencePixel()(remove(i));
    }
  }

  // Now for each pixel axis in the list, get rid of it

  for (int k = (nRemove - 1); k >= 0; k--) {
    if (!csys.removePixelAxis(remove(k), pixelReplacement(k))) return false;
  }
  return true;
}

CoordinateSystem CoordinateUtil::makeCoordinateSystem(const IPosition& shape, bool doLinear) {
  const unsigned int n = shape.nelements();
  CoordinateSystem csys;

  // Attach an ObsInfo record so images that are made
  // with this have something sensible

  ObsInfo obsInfo;
  obsInfo.setObserver(std::string("Karl Jansky"));
  obsInfo.setTelescope(std::string("ALMA"));

  // It must be easier than this...  USe 0.0001
  // so that roundoff does not tick the 0 to 24

  Time time(2000, 1, 1, 0, 0, 0.0001);
  MVTime time2(time);
  MVEpoch time4(time2);
  MEpoch date(time4);
  obsInfo.setObsDate(date);
  csys.setObsInfo(obsInfo);
  //
  if (doLinear) {
    Vector<std::string> names(n);
    for (unsigned int i = 0; i < n; i++) {
      ostringstream oss;
      oss << (i + 1);
      std::string t(oss.str());
      names(i) = "linear" + t;
    }
    CoordinateUtil::addLinearAxes(csys, names, shape);
    return csys;
  }
  //
  bool doneStokes = false;
  bool doneFreq = false;
  //
  if (n == 1) {
    CoordinateUtil::addFreqAxis(csys);
    return csys;
  }
  //
  if (n >= 2) {
    CoordinateUtil::addDirAxes(csys);
  }
  //
  if (n >= 3) {
    if (CoordinateUtil::addStokesAxis(csys, static_cast<unsigned int>(shape(2)))) {
      doneStokes = true;
    } else {
      CoordinateUtil::addFreqAxis(csys);
      doneFreq = true;
    }
  }
  //
  unsigned int nDone = 0;
  if (n >= 4) {
    nDone = 4;
    if (doneStokes) {
      CoordinateUtil::addFreqAxis(csys);
      doneFreq = true;
    } else {
      if (CoordinateUtil::addStokesAxis(csys, static_cast<unsigned int>(shape(3)))) {
        doneStokes = true;
      } else {
        if (!doneFreq) {
          CoordinateUtil::addFreqAxis(csys);
          doneFreq = true;
        } else {
          nDone = 3;
        }
      }
    }
  }

  // Linear for the rest

  if (nDone == 3 || n >= 5) {
    const unsigned int nLeft = n - nDone;
    if (nLeft > 0) {
      IPosition shape2(nLeft);
      Vector<std::string> names(nLeft);
      for (unsigned int i = 0; i < nLeft; i++) {
        shape2(i) = shape(i + nDone);
        ostringstream oss;
        oss << (i + 1);
        std::string t(oss.str());
        names(i) = "linear" + t;
      }
      CoordinateUtil::addLinearAxes(csys, names, shape2);
    }
  }
  return csys;
}

bool CoordinateUtil::makeDirectionMachine(LogIO& os, MDirection::Convert& machine,
                                          const DirectionCoordinate& dirCoordTo,
                                          const DirectionCoordinate& dirCoordFrom,
                                          const ObsInfo& obsTo, const ObsInfo& obsFrom) {
  const MDirection::Types& typeFrom = dirCoordFrom.directionType();
  const MDirection::Types& typeTo = dirCoordTo.directionType();
  bool typesEqual = (typeTo == typeFrom);
  //
  MEpoch epochFrom = obsFrom.obsDate();
  MEpoch epochTo = obsTo.obsDate();
  double t1 = epochFrom.getValue().get();
  double t2 = epochTo.getValue().get();
  bool epochEqual = near(t1, t2);
  //
  std::string telFrom = obsFrom.telescope();
  std::string telTo = obsTo.telescope();
  bool posEqual = (telFrom == telTo);

  // Everything is the same for input and output so we don't
  // need a machine to convert anything

  if (typesEqual && epochEqual && posEqual) return false;

  // Start with simplest machine, just MDirection::Types.  If it does
  // the conversion, that's all we need.  If not, we need more.

  MDirection::Ref refFrom(typeFrom);
  MDirection::Ref refTo(typeTo);
  machine = MDirection::Convert(refFrom, refTo);
  //
  MDirection fromMD;
  dirCoordFrom.toWorld(fromMD, dirCoordFrom.referencePixel());
  bool ok = true;
  try {
    MDirection toMD = machine(fromMD);
  } catch (std::exception& x) {
    ok = false;
  }
  if (ok) {
    if (typeFrom == typeTo) {
      return false;
    } else {
      return true;
    }
  }

  // The conversion failed, so we need either or both of epoch
  // and position in the machine.

  os << LogOrigin("CoordinateUtil", "makeDirectionMachine");
  if (epochFrom.getValue().get() < 0.0 || epochTo.getValue().get() < 0.0)
    os << "The output CoordinateSystem has no valid epoch" << LogIO::EXCEPTION;

  // Now add the epoch to the machine and see if that works

  {
    MeasFrame frameFrom;
    MeasFrame frameTo;
    //
    frameFrom.set(epochFrom);
    frameTo.set(epochTo);
    MDirection::Ref refFrom(typeFrom, frameFrom);
    MDirection::Ref refTo(typeTo, frameTo);
    machine = MDirection::Convert(refFrom, refTo);
    //
    ok = true;
    try {
      MDirection toMD = machine(fromMD);
    } catch (std::exception& x) {
      ok = false;
    }
    if (ok) return true;
  }

  // Now add the position to the machine and see if that works

  if (telFrom == std::string("UNKNOWN")) {
    os << "The output CoordinateSystem has no valid observatory name - cannot divine its position"
       << LogIO::EXCEPTION;
  }
  if (telTo == std::string("UNKNOWN")) {
    os << "The input CoordinateSystem has no valid observatory name - cannot divine its position"
       << LogIO::EXCEPTION;
  }
  //
  MPosition posFrom, posTo;
  findObservatoryOrRaiseException(os, posFrom, telFrom);
  findObservatoryOrRaiseException(os, posTo, telTo);
  //
  {
    MeasFrame frameFrom;
    MeasFrame frameTo;
    //
    frameFrom.set(posFrom);
    frameTo.set(posTo);
    MDirection::Ref refFrom(typeFrom, frameFrom);
    MDirection::Ref refTo(typeTo, frameTo);
    machine = MDirection::Convert(refFrom, refTo);
    //
    ok = true;
    try {
      MDirection toMD = machine(fromMD);
    } catch (std::exception& x) {
      ok = false;
    }
    if (ok) return true;
  }

  // Well looks like we need both

  {
    MeasFrame frameFrom(posFrom, epochFrom);
    MeasFrame frameTo(posTo, epochTo);
    //
    MDirection::Ref refFrom(typeFrom, frameFrom);
    MDirection::Ref refTo(typeTo, frameTo);
    //
    machine = MDirection::Convert(refFrom, refTo);
    ok = true;
    try {
      MDirection toMD = machine(fromMD);
    } catch (std::exception& x) {
      ok = false;
    }
    if (!ok) {
      os << "Unable to convert between the inputand output  "
         << "DirectionCoordinates - this is surprising !" << LogIO::EXCEPTION;
    }
  }
  //
  return true;
}

bool CoordinateUtil::makeFrequencyMachine(LogIO& os, MFrequency::Convert& machine, int, int,
                                          const CoordinateSystem& coordsTo,
                                          const CoordinateSystem& coordsFrom, const Unit& unit) {
  MDirection dirTo, dirFrom;
  {
    Coordinate::Type type = Coordinate::DIRECTION;
    int afterCoord = -1;
    int c = coordsTo.findCoordinate(type, afterCoord);
    if (c < 0) {
      os << "No Direction coordinate in 'to' CoordinateSystem" << LogIO::EXCEPTION;
    }
    const DirectionCoordinate& dCoord = coordsTo.directionCoordinate(c);
    const Vector<double>& rp = dCoord.referencePixel();
    if (!dCoord.toWorld(dirTo, rp)) {
      os << dCoord.errorMessage() << LogIO::EXCEPTION;
    }
  }
  //
  {
    Coordinate::Type type = Coordinate::DIRECTION;
    int afterCoord = -1;
    int c = coordsFrom.findCoordinate(type, afterCoord);
    if (c < 0) {
      os << "No Direction coordinate in 'from' CoordinateSystem" << LogIO::EXCEPTION;
    }
    const DirectionCoordinate& dCoord = coordsFrom.directionCoordinate(c);
    const Vector<double>& rp = dCoord.referencePixel();
    if (!dCoord.toWorld(dirFrom, rp)) {
      os << dCoord.errorMessage() << LogIO::EXCEPTION;
    }
  }
  //
  MFrequency::Types typeTo, typeFrom;
  {
    Coordinate::Type type = Coordinate::SPECTRAL;
    int afterCoord = -1;
    int c = coordsTo.findCoordinate(type, afterCoord);
    if (c < 0) {
      os << "No Spectral coordinate in 'to' CoordinateSystem" << LogIO::EXCEPTION;
    }
    const SpectralCoordinate& sCoord = coordsTo.spectralCoordinate(c);
    typeTo = sCoord.frequencySystem();
  }
  {
    Coordinate::Type type = Coordinate::SPECTRAL;
    int afterCoord = -1;
    int c = coordsFrom.findCoordinate(type, afterCoord);
    if (c < 0) {
      os << "No Spectral coordinate in 'from' CoordinateSystem" << LogIO::EXCEPTION;
    }
    const SpectralCoordinate& sCoord = coordsFrom.spectralCoordinate(c);
    typeFrom = sCoord.frequencySystem();
  }
  //
  const ObsInfo& obsInfoTo = coordsTo.obsInfo();
  const ObsInfo& obsInfoFrom = coordsFrom.obsInfo();
  //
  std::string telFrom = obsInfoFrom.telescope();
  std::string telTo = obsInfoTo.telescope();
  MPosition posFrom, posTo;

  findObservatoryOrRaiseException(os, posFrom, telFrom);
  findObservatoryOrRaiseException(os, posTo, telTo);
  //
  return makeFrequencyMachine(os, machine, typeTo, typeFrom, dirTo, dirFrom, obsInfoTo.obsDate(),
                              obsInfoFrom.obsDate(), posTo, posFrom, unit);
}

void CoordinateUtil::findObservatoryOrRaiseException(LogIO& os, MPosition& pos, const std::string& tel) {
  bool found = MeasTable::Observatory(pos, tel);

  if (!found) {
    os << "Cannot find the observatory name " << tel << " in the CASA" << endl;
    os << "database.  Please request that it be added." << LogIO::EXCEPTION;
  }
}

bool CoordinateUtil::makeFrequencyMachine(LogIO& os, MFrequency::Convert& machine,
                                          MFrequency::Types typeTo, MFrequency::Types typeFrom,
                                          const MDirection& dirTo, const MDirection& dirFrom,
                                          const MEpoch& epochTo, const MEpoch& epochFrom,
                                          const MPosition& posTo, const MPosition& posFrom,
                                          const Unit& unit) {
  // Create frames

  MeasFrame frameFrom;
  MeasFrame frameTo;

  // Add Direction

  frameFrom.set(dirFrom);
  frameTo.set(dirTo);

  // Add Epoch

  os << LogOrigin("CoordinateUtil", "makeFrequencyMachine");
  if (epochFrom.getValue().get() < 0.0)
    os << "The output CoordinateSystem has no valid epoch" << LogIO::EXCEPTION;
  if (epochTo.getValue().get() < 0.0)
    os << "The input CoordinateSystem has no valid epoch" << LogIO::EXCEPTION;
  frameFrom.set(epochFrom);
  frameTo.set(epochTo);

  // Add the position

  frameFrom.set(posFrom);
  frameTo.set(posTo);

  // Make the machine

  MFrequency::Ref refFrom(typeFrom, frameFrom);
  MFrequency::Ref refTo(typeTo, frameTo);
  machine = MFrequency::Convert(unit, refFrom, refTo);

  // Test a conversion

  bool ok = true;
  MFrequency freqTo;
  Quantum<double> freq(1.0e9, Unit(std::string("Hz")));
  MFrequency freqFrom(freq, typeFrom);
  try {
    freqTo = machine(freqFrom);
  } catch (std::exception& x) {
    ok = false;
  }
  if (!ok) {
    os << LogIO::WARN;
    os << "Unable to convert between the input and output SpectralCoordinates" << endl;
    os << "this probably means one is in the REST frame which requires" << endl;
    os << "the radial velocity - this is not implemented yet" << LogIO::POST;
  }
  //
  return ok;
}

bool CoordinateUtil::holdsSky(bool& holdsOneSkyAxis, const CoordinateSystem& csys,
                              Vector<int> pixelAxes) {
  AlwaysAssert(pixelAxes.nelements() == 2, AipsError);
  //
  holdsOneSkyAxis = false;
  int dirCoordinate = csys.findCoordinate(Coordinate::DIRECTION);
  if (dirCoordinate != -1) {
    Vector<int> dirPixelAxes = csys.pixelAxes(dirCoordinate);
    if ((dirPixelAxes(0) == pixelAxes(0) && dirPixelAxes(1) == pixelAxes(1)) ||
        (dirPixelAxes(0) == pixelAxes(1) && dirPixelAxes(1) == pixelAxes(0))) {
      return true;
    }
    //
    if ((pixelAxes(0) == dirPixelAxes(0) && pixelAxes(1) != dirPixelAxes(1)) ||
        (pixelAxes(0) != dirPixelAxes(0) && pixelAxes(1) == dirPixelAxes(1)) ||
        (pixelAxes(0) == dirPixelAxes(1) && pixelAxes(1) != dirPixelAxes(0)) ||
        (pixelAxes(0) != dirPixelAxes(1) && pixelAxes(1) == dirPixelAxes(0))) {
      holdsOneSkyAxis = true;
    }
  }
  return false;
}

void CoordinateUtil::setNiceAxisLabelUnits(CoordinateSystem& csys) {
  for (unsigned int i = 0; i < csys.nCoordinates(); i++) {
    Coordinate::Type type = csys.type(i);
    if (type == Coordinate::DIRECTION) {
      setDirectionUnit(csys, std::string("deg"), i);
    } else if (type == Coordinate::SPECTRAL) {
      SpectralCoordinate coord(csys.spectralCoordinate(i));
      Vector<std::string> str(coord.nWorldAxes());
      for (unsigned int j = 0; j < str.nelements(); j++) str(j) = "km/s";
      MDoppler::Types oldDoppler = coord.velocityDoppler();
      coord.setVelocity(std::string("km/s"), oldDoppler);
      csys.replaceCoordinate(coord, i);
    }
  }
}

bool CoordinateUtil::findSky(std::string& errorMessage, int& dC, Vector<int>& pixelAxes,
                             Vector<int>& worldAxes, const CoordinateSystem& csys)
//
// Assumes only one DirectionCoordinate .   {pixel,world}Axes says where
// in the CS the DirectionCoordinate axes are
//
{
  CoordinateUtil::findDirectionAxes(pixelAxes, worldAxes, dC, csys);
  if (dC < 0 || pixelAxes.nelements() != 2 || worldAxes.nelements() != 2) {
    errorMessage = "Image does not have 2 sky coordinate axes";
    return false;
  }
  //
  for (unsigned int i = 0; i < 2; i++) {
    if (pixelAxes(i) == -1 || worldAxes(i) == -1) {
      errorMessage = "Image does not have 2 sky coordinate axes";
      return false;
    }
  }
  //
  return true;
}

Stokes::StokesTypes CoordinateUtil::findSingleStokes(LogIO& os, const CoordinateSystem& csys,
                                                     unsigned int pixel) {
  Stokes::StokesTypes stokes(Stokes::Undefined);
  int stokesCoordinateNumber = csys.findCoordinate(Coordinate::STOKES);
  if (stokesCoordinateNumber == -1) {
    os << LogIO::WARN << "There is no Stokes coordinate in the CoordinateSystem - assuming Stokes I"
       << LogIO::POST;
    stokes = Stokes::I;
  } else {
    StokesCoordinate stokesCoordinate = csys.stokesCoordinate(stokesCoordinateNumber);
    //
    // Find out what Stokes the specified pixel belongs to.
    //
    if (!stokesCoordinate.toWorld(stokes, int(pixel))) {
      os << "StokesCoordinate conversion failed because " << stokesCoordinate.errorMessage()
         << LogIO::EXCEPTION;
    }
  }
  return stokes;
}

std::string CoordinateUtil::formatCoordinate(const IPosition& pixel, const CoordinateSystem& csys,
                                        int precision) {
  ThrowIf(pixel.size() != csys.nPixelAxes(),
          "Number of elements in pixel (" + std::to_string(pixel.size()) +
              ") must be equal to number of pixel axes in coordinate system (" +
              std::to_string(csys.nPixelAxes()) + ")");
  Vector<double> pixel2(csys.nPixelAxes());
  for (unsigned int i = 0; i < pixel2.nelements(); i++) {
    pixel2(i) = pixel(i);
  }
  return CoordinateUtil::formatCoordinate(pixel2, csys, precision);
}

std::string CoordinateUtil::formatCoordinate(const Vector<double>& pixel, const CoordinateSystem& csys,
                                        int precision) {
  Vector<double> world;
  if (!csys.toWorld(world, pixel)) {
    std::string err = std::string("Error converting coordinate position because ") + csys.errorMessage();
    throw(AipsError(err));
  }
  std::string s2;
  for (unsigned int i = 0; i < world.nelements(); i++) {
    std::string u;
    std::string tmp = csys.format(u, Coordinate::DEFAULT, world(i), i, true, true, precision);
    std::string s = (u.empty()) ? tmp : tmp + u;

    s2 += (i == 0) ? s : ", " + s;
  }

  return s2;
}

int CoordinateUtil::compareCoordinates(const CoordinateSystem& thiscsys,
                                       const CoordinateSystem& thatcsys) {
  // This is the real conformance checker.
  /////  return coordinates().nearPixel (other.coordinates());
  // See how the coordinate systems compare.
  Vector<int> thisWorldAxes;
  Vector<int> thatWorldAxes;
  Vector<bool> refChange;
  if (!thiscsys.worldMap(thatWorldAxes, thisWorldAxes, refChange, thatcsys)) {
    return 9;
  }
  // This must be a subset of that or that a subset of this.
  // We are interested in pixel axes only, so transform the world axes
  // to pixel axes and remove world axes without pixel axes.
  Vector<int> thisPixelAxes = toPixelAxes(thiscsys, thatcsys, thisWorldAxes);
  Vector<int> thatPixelAxes = toPixelAxes(thatcsys, thiscsys, thatWorldAxes);
  // thisPixelAxes tells which pixel axes of this are part of that.
  // thatPixelAxes tells which pixel axes of that are part of this.
  // Check if the axes are in the correct order (ascending).
  // I.e. it is not supported that this and that have the same axes,
  // but in a different order.
  if (!checkOrder(thisPixelAxes)) {
    return 9;
  }
  if (!checkOrder(thatPixelAxes)) {
    return 9;
  }
  // Only one of the coordinate systems can be a subset.
  bool thisIsSubSet = anyLT(thatPixelAxes, 0);
  bool thatIsSubSet = anyLT(thisPixelAxes, 0);
  if (thisIsSubSet) {
    if (thatIsSubSet) {
      return 9;
    }
    return -1;
  } else if (thatIsSubSet) {
    return 1;
  }
  return 0;  // equal
}

Vector<int> CoordinateUtil::toPixelAxes(const CoordinateSystem& thiscsys,
                                        const CoordinateSystem& thatcsys,
                                        const Vector<int>& worldAxes) {
  // Map the world axes to pixel axes.
  Vector<int> pixelAxes(thiscsys.nPixelAxes(), -1);
  for (unsigned int i = 0; i < worldAxes.nelements(); i++) {
    if (worldAxes(i) >= 0) {
      int pixAxis = thiscsys.worldAxisToPixelAxis(i);
      if (pixAxis >= 0) {
        pixelAxes(pixAxis) = thatcsys.worldAxisToPixelAxis(worldAxes(i));
      }
    }
  }
  return pixelAxes;
}

bool CoordinateUtil::checkOrder(const Vector<int>& pixelAxes) {
  // Check if the mapped axes are in ascending order. I.e. we do not allow
  // that the order of axes in 2 images is different.
  int last = -1;
  for (unsigned int i = 0; i < pixelAxes.nelements(); i++) {
    if (pixelAxes(i) >= 0) {
      if (pixelAxes(i) <= last) {
        return false;
      }
      last = pixelAxes(i);
    }
  }
  return true;
}

bool CoordinateUtil::findExtendAxes(IPosition& newAxes, IPosition& stretchAxes,
                                    const IPosition& newShape, const IPosition& oldShape,
                                    const CoordinateSystem& newcsys,
                                    const CoordinateSystem& oldcsys) {
  Vector<int> oldWorldAxes;
  Vector<int> newWorldAxes;
  Vector<bool> refChange;
  if (!oldcsys.worldMap(newWorldAxes, oldWorldAxes, refChange, newcsys)) {
    return false;
  }
  // Old must be a subset of new.
  // We are interested in pixel axes only, so transform the world axes
  // to pixel axes and remove world axes without pixel axes.
  Vector<int> oldPixelAxes = toPixelAxes(oldcsys, newcsys, oldWorldAxes);
  Vector<int> newPixelAxes = toPixelAxes(newcsys, oldcsys, newWorldAxes);
  // oldPixelAxes tells which pixel axes of old are not part of new.
  // newPixelAxes tells which pixel axes of new are not part of old.
  // Check if the axes are in the correct order.
  if (!checkOrder(oldPixelAxes)) {
    return false;
  }
  if (!checkOrder(newPixelAxes)) {
    return false;
  }
  // Old must be a subset of new.
  if (anyLT(oldPixelAxes, 0)) {
    return false;
  }
  // Find the new and stretch axes.
  unsigned int nrdim = newPixelAxes.nelements();
  if (nrdim != newShape.nelements()) {
    return false;
  }
  newAxes.resize(nrdim);
  stretchAxes.resize(nrdim);
  unsigned int nrn = 0;
  unsigned int nrs = 0;
  for (unsigned int i = 0; i < nrdim; i++) {
    if (newPixelAxes(i) < 0) {
      newAxes(nrn++) = i;
    } else {
      if (i - nrn > oldShape.nelements()) {
        return false;
      }
      if (oldShape(i - nrn) == 1 && newShape(i) > 1) {
        stretchAxes(nrs++) = i;
      }
    }
  }
  newAxes.resize(nrn);
  stretchAxes.resize(nrs);
  return true;
}

bool CoordinateUtil::cylindricalFix(CoordinateSystem& csys, std::string& errorMessage,
                                    const IPosition& shape) {
  Vector<int> pixelAxes, worldAxes;
  int coord;
  findDirectionAxes(pixelAxes, worldAxes, coord, csys);
  if (coord < 0) return true;
  //
  if (pixelAxes.nelements() < 2 || worldAxes.nelements() < 2) {
    errorMessage = std::string("not enough pixel or world axes in DirectionCoordinate");
    return false;
  }

  // check shape here

  DirectionCoordinate dirCoord(csys.directionCoordinate(coord));
  if (pixelAxes[0] < 0 || pixelAxes[1] < 0 ||
      !dirCoord.cylindricalFix(shape(pixelAxes[0]), shape(pixelAxes[1]))) {
    errorMessage = dirCoord.errorMessage();
    return false;
  }
  //
  csys.replaceCoordinate(dirCoord, coord);
  return true;
}

bool CoordinateUtil::setVelocityState(std::string& errorMsg, CoordinateSystem& csys, const std::string& unit,
                                      const std::string& spcquant) {
  static Unit kms(std::string("km/s"));
  //
  int after = -1;
  int iS = csys.findCoordinate(Coordinate::SPECTRAL, after);
  if (iS >= 0) {
    SpectralCoordinate sCoord = csys.spectralCoordinate(iS);

    // Get current state
    // cout << "setVelocityState unit: " << unit << " spcquant: " << spcquant << endl;
    MDoppler::Types oldDoppler = sCoord.velocityDoppler();
    std::string oldVelUnit = sCoord.velocityUnit();
    SpectralCoordinate::SpecType oldspcType = sCoord.nativeType();

    // Prepare new state

    MDoppler::Types newDoppler(oldDoppler);
    std::string newVelUnit(oldVelUnit);
    SpectralCoordinate::SpecType newspcType(oldspcType);

    // Find new Doppler or spectral state, if any

    if (!spcquant.empty()) {
      if (!MDoppler::getType(newDoppler, spcquant) &&
          !SpectralCoordinate::stringtoSpecType(newspcType, spcquant)) {
        errorMsg = std::string("Illegal velocity Doppler/spectral type");
        return false;
      }
    }

    // Find new spectral unit if any

    if (!unit.empty()) {
      newVelUnit = unit;
    }

    // Set new doppler.

    if (!sCoord.setVelocity(newVelUnit, newDoppler)) {
      errorMsg = sCoord.errorMessage();
      return false;
    }

    // Set new spectral type.

    if (!sCoord.setNativeType(newspcType)) {
      errorMsg = sCoord.errorMessage();
      return false;
    }

    // Replace in CS

    csys.replaceCoordinate(sCoord, iS);
  }
  return true;
}

bool CoordinateUtil::setSpectralState(std::string& errorMsg, CoordinateSystem& csys, const std::string& unit,
                                      const std::string& spcquant) {
  static Unit KMS(std::string("km/s"));
  static Unit HZ(std::string("GHz"));
  static Unit M(std::string("m"));
  //

  // cout << "setSpectralState unit: " << unit << " spcype: " << spcquant << endl;

  int after = -1;
  int iS = csys.findCoordinate(Coordinate::SPECTRAL, after);
  if (iS >= 0) {
    SpectralCoordinate sCoord = csys.spectralCoordinate(iS);

    // Prepare new state

    MDoppler::Types newDoppler(sCoord.velocityDoppler());
    std::string newVelUnit(sCoord.velocityUnit());
    std::string newWaveUnit(sCoord.wavelengthUnit());
    SpectralCoordinate::SpecType newspcType = sCoord.nativeType();
    Vector<std::string> newWorldAxisUnits(sCoord.worldAxisUnits().copy());

    // Find new Doppler, if any

    if (!spcquant.empty()) {
      if (!MDoppler::getType(newDoppler, spcquant) &&
          !SpectralCoordinate::stringtoSpecType(newspcType, spcquant)) {
        errorMsg = std::string("Illegal velocity Doppler/spectral type");
        return false;
      }
    }

    // If the spectral unit is consistent with Hz, we update the world
    // axis units.  If it is consistent with km/s we update the
    // velocity state

    if (!unit.empty()) {
      Unit t(unit);
      if (t == HZ) {
        // cout << "New HZ" << endl;
        newWorldAxisUnits[0] = unit;
      } else if (t == KMS) {
        // cout << "New velocity" << endl;
        newVelUnit = unit;
      } else if (t == M) {
        // cout << "New wavelength unit " <<endl;
        newWaveUnit = unit;
        // newWorldAxisUnits[0] = "Hz";
      } else {
        errorMsg = std::string("Illegal spectral unit");
        return false;
      }
    }

    // Set new state.

    if (!sCoord.setVelocity(newVelUnit, newDoppler)) {
      errorMsg = sCoord.errorMessage();
      return false;
    }
    //
    if (!sCoord.setWorldAxisUnits(newWorldAxisUnits)) {
      errorMsg = sCoord.errorMessage();
      return false;
    }

    //
    if (!sCoord.setWavelengthUnit(newWaveUnit)) {
      errorMsg = sCoord.errorMessage();
      return false;
    }

    // Set spectral type.
    if (!sCoord.setNativeType(newspcType)) {
      errorMsg = sCoord.errorMessage();
      return false;
    }

    // Replace in CS

    csys.replaceCoordinate(sCoord, iS);
  }
  return true;
}

bool CoordinateUtil::setSpectralFormatting(std::string& errorMsg, CoordinateSystem& csys,
                                           const std::string& unit, const std::string& spcquant)
//
// This function sets the default formatting unit of the SpectralCoordinate in a
// CoordinateSystem to that given.  It also updates the internal state
// of the velocity machine in that SC to reflect the given Doppler.  This
// is because SC::format used the SC::frequencytovelocity functions to convert
// to velocity and the Doppler is embedded in this.  To get this dependency out,
// the formatter would need its own velocity machine and interface to set
// the frame and Doppler.
//
{
  int after = -1;
  int iS = csys.findCoordinate(Coordinate::SPECTRAL, after);
  if (iS >= 0) {
    SpectralCoordinate sCoord = csys.spectralCoordinate(iS);

    // Set format Unit
    // cout << "setSpectralFormatting unit: " << unit << " spcquant: " << spcquant << endl;

    sCoord.setFormatUnit(unit);

    // Velocity State

    MDoppler::Types oldDoppler = sCoord.velocityDoppler();
    std::string oldVelUnit = sCoord.velocityUnit();
    SpectralCoordinate::SpecType oldspcType = sCoord.nativeType();
    //
    MDoppler::Types newDoppler(oldDoppler);
    std::string newVelUnit(oldVelUnit);
    SpectralCoordinate::SpecType newspcType(oldspcType);

    // Find new Doppler, if any

    if (!spcquant.empty()) {
      if (!MDoppler::getType(newDoppler, spcquant) &&
          !SpectralCoordinate::stringtoSpecType(newspcType, spcquant)) {
        errorMsg = std::string("Illegal velocity Doppler/spectral state - no change");
        newDoppler = oldDoppler;
        newspcType = oldspcType;
        return false;
      }
    }
    //
    if (oldDoppler != newDoppler) {
      if (!sCoord.setVelocity(newVelUnit, newDoppler)) {
        errorMsg = sCoord.errorMessage();
        return false;
      }
    }

    // Set spectral type.
    if (newspcType != oldspcType) {
      if (!sCoord.setNativeType(newspcType)) {
        errorMsg = sCoord.errorMessage();
        return false;
      }
    }

    // Replace in CS

    csys.replaceCoordinate(sCoord, iS);
  }
  //
  return true;
}

bool CoordinateUtil::isSky(LogIO& os, const CoordinateSystem& cSys) {
  const unsigned int nPixelAxes = cSys.nPixelAxes();

  if (nPixelAxes != 2) {
    os << "The CoordinateSystem is not two dimensional. It has " << nPixelAxes << " dimensions"
       << LogIO::EXCEPTION;
  }
  bool xIsLong = true;
  int dirCoordinate = cSys.findCoordinate(Coordinate::DIRECTION);
  if (dirCoordinate == -1) {
    os << "There is no DirectionCoordinate (sky) in this CoordinateSystem" << LogIO::EXCEPTION;
  }
  Vector<int> dirPixelAxes = cSys.pixelAxes(dirCoordinate);
  if (dirPixelAxes(0) == -1 || dirPixelAxes(1) == -1) {
    os << "The pixel axes for the DirectionCoordinate have been removed" << LogIO::EXCEPTION;
  }

  // Which axis is longitude and which is latitude

  if (dirPixelAxes(0) == 0 && dirPixelAxes(1) == 1) {
    xIsLong = true;
  } else {
    xIsLong = false;
  }
  return xIsLong;
}

bool CoordinateUtil::setRestFrequency(std::string& errorMsg, CoordinateSystem& cSys, const std::string& unit,
                                      const double& value) {
  static Unit HZ(std::string("GHz"));
  static Unit M(std::string("m"));
  //

  int after = -1;
  int iS = cSys.findCoordinate(Coordinate::SPECTRAL, after);
  if (iS >= 0) {
    SpectralCoordinate sCoord = cSys.spectralCoordinate(iS);

    // Check for weird value

    if (value < 0.0) {
      errorMsg = std::string("The rest frequency/wavelength is below zero!");
      return false;
    } else if (isNaN(value)) {
      errorMsg = std::string("The rest frequency/wavelength is NaN!");
      return false;
    } else if (isInf(value)) {
      errorMsg = std::string("The rest frequency/wavelength is InF!");
      return false;
    }

    // Get the old rest frequency and unit

    double oldValue = sCoord.restFrequency();
    Unit oldUnit = Unit(sCoord.worldAxisUnits()(0));

    // Check whether something has to be done

    if (!unit.empty() && (value != oldValue) && (value > 0 || oldValue > 0)) {
      // Make sure the unit conforms with m or Hz
      Unit t(unit);
      if (t != HZ && t != M) {
        errorMsg = std::string("Illegal spectral unit");
        return false;
      }

      // Compute the rest frequency in the given units from the input

      Quantity newQuant = Quantity(value, Unit(unit));
      MVFrequency newFreq = MVFrequency(newQuant);
      double newValue = newFreq.get(oldUnit).getValue();

      // Exclude weird numbers

      if (isNaN(newValue)) {
        errorMsg = std::string("The new rest frequency/wavelength is NaN!");
        return false;
      } else if (isInf(newValue)) {
        errorMsg = std::string("The new rest frequency/wavelength is InF!");
        return false;
      }

      // Set the new rest frequency

      if (!sCoord.setRestFrequency(newValue)) {
        errorMsg = sCoord.errorMessage();
        return false;
      }
    }

    // Replace in CS

    cSys.replaceCoordinate(sCoord, iS);
  }
  return true;
}

bool CoordinateUtil::setSpectralConversion(std::string& errorMsg, CoordinateSystem& cSys,
                                           const std::string frequencySystem) {
  // Set conversion type.  This lets the SC convert to other frequency systems
  // We need some extra info from the ObsInfo for the Spectral conversion layer
  // We avoid trying to fish it out unless we have to, because it might
  // not be present and we would get unecessary failures.

  int after = -1;
  int iS = cSys.findCoordinate(Coordinate::SPECTRAL, after);
  if (iS >= 0) {
    SpectralCoordinate coord(cSys.spectralCoordinate(iS));
    MFrequency::Types oldctype;
    MEpoch epoch;
    MPosition position;
    MDirection direction;
    coord.getReferenceConversion(oldctype, epoch, position, direction);
    //
    MFrequency::Types ctype;
    if (!MFrequency::getType(ctype, frequencySystem)) {
      errorMsg = std::string("invalid frequency system");
      return false;
    }
    //
    if (ctype != oldctype) {
      // We also need a direction. Use the reference if we can find one

      after = -1;
      int cD = cSys.findCoordinate(Coordinate::DIRECTION, after);
      if (cD < 0) {
        errorMsg = std::string("No DirectionCoordinate; cannot set Spectral conversion layer");
        return false;
      } else {
        const DirectionCoordinate& dCoord = cSys.directionCoordinate(cD);
        const Vector<double>& rp = dCoord.referencePixel();
        if (!dCoord.toWorld(direction, rp)) {
          errorMsg = dCoord.errorMessage();
          return false;
        }

        // Now find the epoch and position

        const ObsInfo& oi = cSys.obsInfo();
        std::string telescope = oi.telescope();
        if (!MeasTable::Observatory(position, telescope)) {
          errorMsg = std::string("Cannot find observatory; cannot set Spectral conversion layer");
          return false;
        } else {
          epoch = oi.obsDate();
          double t = epoch.getValue().get();
          if (t <= 0.0) {
            errorMsg = std::string("Epoch not valid; cannot set Spectral conversion layer");
            return false;
          } else {
            coord.setReferenceConversion(ctype, epoch, position, direction);
          }
        }
      }
    }
    //
    cSys.replaceCoordinate(coord, iS);
  }
  return true;
}

bool CoordinateUtil::setDirectionUnit(CoordinateSystem& csys, const std::string& unit, int which) {
  // FInd DC

  Vector<int> pixelAxes, worldAxes;
  int iC = which;
  if (iC < 0) {
    CoordinateUtil::findDirectionAxes(pixelAxes, worldAxes, iC, csys);
  } else {
    worldAxes = csys.worldAxes(iC);
  }
  //
  if (iC >= 0) {
    // Fill  a vector of units for the unremoved DC axes

    unsigned int nWorldAxes = 0;
    for (unsigned int i = 0; i < worldAxes.nelements(); i++) {
      if (worldAxes[i] >= 0) nWorldAxes++;
    }
    Vector<std::string> units(nWorldAxes);
    units = unit;

    // Now set them

    return CoordinateUtil::setCoordinateUnits(csys, units, iC);
  }
  return true;
}

bool CoordinateUtil::setDirectionConversion(std::string& errorMsg, CoordinateSystem& csys,
                                            const std::string directionSystem) {
  int after = -1;
  int iS = csys.findCoordinate(Coordinate::DIRECTION, after);
  if (iS >= 0) {
    // Convert code from String

    std::string code = directionSystem;
    ToUpperCaseInPlace(code);
    MDirection::Types type;
    if (!MDirection::getType(type, code)) {
      errorMsg = std::string("Invalid direction reference system");
      return false;
    }

    // Update and replace

    DirectionCoordinate coord = csys.directionCoordinate(iS);
    coord.setReferenceConversion(type);
    csys.replaceCoordinate(coord, iS);
  }
  return true;
}

bool CoordinateUtil::setCoordinateUnits(CoordinateSystem& csys, const Vector<std::string>& units,
                                        unsigned int which) {
  AlwaysAssert(which < csys.nCoordinates(), AipsError);

  // Find the world axes for this coordinate

  Vector<int> worldAxes = csys.worldAxes(which);
  unsigned int nWorldAxes = 0;
  for (unsigned int i = 0; i < worldAxes.nelements(); i++) {
    if (worldAxes[i] >= 0) nWorldAxes++;
  }

  // Make sure we have the right number

  AlwaysAssert(nWorldAxes == units.nelements(), AipsError);

  // Find the world units vector for this CS

  Vector<std::string> tUnits = csys.worldAxisUnits().copy();

  // Now slot in the new units.  For the removed axes, their units
  // are unchanged.  They can never be brought back so it doesn't matter.

  unsigned int j = 0;
  for (unsigned int i = 0; i < worldAxes.nelements(); i++) {
    if (worldAxes[i] >= 0) {
      tUnits[worldAxes[i]] = units[j];
      j++;
    }
  }
  //
  return csys.setWorldAxisUnits(tUnits);
}

Coordinate::Type CoordinateUtil::findPixelAxis(const CoordinateSystem& csys, int axis) {
  int coord, axisInCoordinate;
  csys.findPixelAxis(coord, axisInCoordinate, axis);
  if (coord < 0) {
    throw(AipsError("Given pixel axis does not exist in CoordinateSystem"));
  }
  //
  return csys.type(coord);
}

Coordinate::Type CoordinateUtil::findWorldAxis(const CoordinateSystem& csys, int axis) {
  int coord, axisInCoordinate;
  csys.findWorldAxis(coord, axisInCoordinate, axis);
  if (coord < 0) {
    throw(AipsError("Given world axis does not exist in CoordinateSystem"));
  }
  //
  return csys.type(coord);
}

bool CoordinateUtil::dropRemovedAxes(CoordinateSystem& csysOut, const CoordinateSystem& csysIn,
                                     bool preserveAxesOrder) {
  bool dropped = false;
  CoordinateSystem tmp;
  csysOut = tmp;

  csysOut.setObsInfo(csysIn.obsInfo());

  Vector<int> removeWorld(csysIn.nPixelAxes());
  Vector<int> removePixel(csysIn.nWorldAxes());

  unsigned int k = 0;
  unsigned int l = 0;
  vector<int> worldAxesOrder;
  vector<int> pixelAxesOrder;
  for (unsigned int i = 0; i < csysIn.nCoordinates(); i++) {
    const Vector<int>& pixelAxesIn = csysIn.pixelAxes(i);
    const Vector<int>& worldAxesIn = csysIn.worldAxes(i);
    AlwaysAssert(pixelAxesIn.nelements() == worldAxesIn.nelements(), AipsError);

    bool allRemoved = allEQ(pixelAxesIn, -1) && allEQ(worldAxesIn, -1);
    if (allRemoved) {
      dropped = true;
    } else {
      csysOut.addCoordinate(csysIn.coordinate(i));
      if (preserveAxesOrder) {
        for (unsigned int m = 0; m < pixelAxesIn.size(); m++) {
          if (worldAxesIn[m] >= 0) {
            worldAxesOrder.push_back(worldAxesIn[m]);
          }
          if (pixelAxesIn[m] >= 0) {
            pixelAxesOrder.push_back(pixelAxesIn[m]);
          }
        }
      }

      // Maintain a list of axes to do virtual removal of

      int c = csysOut.nCoordinates() - 1;
      Vector<int> pixelAxesOut = csysOut.pixelAxes(c);
      Vector<int> worldAxesOut = csysOut.worldAxes(c);
      AlwaysAssert(pixelAxesOut.nelements() == worldAxesOut.nelements(), AipsError);
      AlwaysAssert(pixelAxesIn.nelements() == worldAxesIn.nelements(), AipsError);
      const unsigned int n = worldAxesOut.nelements();

      for (unsigned int j = 0; j < n; j++) {
        if (worldAxesIn(j) < 0) {  // Both world & pixel removed
          removeWorld(k) = worldAxesOut(j);
          k++;
        } else if (pixelAxesIn(j) < 0) {
          removePixel(l) = pixelAxesOut(j);
          l++;
        }
      }
    }
  }

  // There should be no axes in common in these two lists because
  // when a world axis is removed, so is its pixel axis

  double replacement;

  if (k > 0) {
    removeWorld.resize(k, true);
    GenSort<int>::sort(removeWorld, Sort::Descending, Sort::NoDuplicates);

    for (unsigned int i = 0; i < removeWorld.nelements(); i++) {
      replacement = csysIn.referenceValue()(removeWorld[i]);
      csysOut.removeWorldAxis(removeWorld[i], replacement);
    }
  }
  if (l > 0) {
    removePixel.resize(l, true);
    GenSort<int>::sort(removePixel, Sort::Descending, Sort::NoDuplicates);
    //
    for (unsigned int i = 0; i < removePixel.nelements(); i++) {
      replacement = csysIn.referencePixel()(removePixel[i]);
      csysOut.removePixelAxis(removePixel[i], replacement);
    }
  }
  if (preserveAxesOrder) {
    csysOut.transpose(Vector<int>(worldAxesOrder), Vector<int>(pixelAxesOrder));
  }
  return dropped;
}

CoordinateSystem CoordinateUtil::makeBinnedCoordinateSystem(const IPosition& factors,
                                                            const CoordinateSystem& csysIn,
                                                            bool failOnStokes) {
  const unsigned int nDim = factors.nelements();
  AlwaysAssert(csysIn.nPixelAxes() == nDim, AipsError);

  // Check Stokes.

  if (failOnStokes) {
    int coord, axisInCoord;
    for (unsigned int i = 0; i < nDim; i++) {
      if (factors(i) != 1) {
        csysIn.findPixelAxis(coord, axisInCoord, i);
        if (csysIn.type(coord) == Coordinate::STOKES) {
          throw(AipsError("You cannot rebin a Stokes axis"));
        }
      }
    }
  }

  // Set output values

  Vector<double> incrIn(csysIn.increment().copy());
  Vector<double> incrOut(incrIn.copy());
  Vector<double> refPixIn(csysIn.referencePixel().copy());
  Vector<double> refPixOut(refPixIn.copy());

  // Loop over pixel axes

  for (unsigned int pA = 0; pA < nDim; pA++) {
    refPixOut(pA) = (refPixIn(pA) + 0.5) / factors[pA] - 0.5;
    //
    int wA = csysIn.pixelAxisToWorldAxis(pA);
    if (wA >= 0) {
      incrOut(wA) *= double(factors[pA]);
    }
  }
  //
  CoordinateSystem csysOut(csysIn);
  csysOut.setReferencePixel(refPixOut);
  csysOut.setIncrement(incrOut);
  //
  return csysOut;
}

std::string CoordinateUtil::axisLabel(const Coordinate& coord, unsigned int axis, bool doWorld,
                                 bool doAbs, bool doVel) {
  std::string axisName = coord.worldAxisNames()(axis);
  //
  std::string nativeUnit = coord.worldAxisUnits()(axis);
  //
  Coordinate::Type ctype = coord.type();
  std::string base;
  //
  if (ctype == Coordinate::DIRECTION) {
    const DirectionCoordinate& dcoord = dynamic_cast<const DirectionCoordinate&>(coord);
    //
    MDirection::Types dtype = dcoord.directionType();
    MDirection::Types ctype;
    dcoord.getReferenceConversion(ctype);
    //
    bool isLong = (axis == 0);

    // Depending on the requested labelling type, we convert
    // the axis unit name to something sensible. This is
    // because it's confusing to see Galactic coordinates
    // called 'Right Ascension' say.

    unsigned int ctypeI = static_cast<unsigned int>(ctype);
    MDirection::GlobalTypes gType = MDirection::globalType(ctypeI);
    if (dtype != ctype) {
      if (gType == MDirection::GRADEC) {
        if (isLong) {
          axisName = "Right Ascension";
        } else {
          axisName = "Declination";
        }
      } else if (gType == MDirection::GHADEC) {
        if (isLong) {
          axisName = "Hour Angle";
        } else {
          axisName = "Declination";
        }
      } else if (gType == MDirection::GAZEL) {
        if (isLong) {
          axisName = "Azimuth";
        } else {
          axisName = "Elevation";
        }
      } else if (gType == MDirection::GLONGLAT) {
        if (isLong) {
          axisName = "Longitude";
        } else {
          axisName = "Latitude";
        }
      }
    }
    //
    std::string stype = MDirection::showType(ctype);
    if (doAbs) {
      if (doWorld) {
        base = stype + std::string(" ") + axisName;
      } else {
        base = stype + std::string(" ") + axisName + std::string(" (pixels)");
      }
    } else {
      base = std::string("Relative ") + stype + std::string(" ") + axisName + std::string(" (") + nativeUnit +
             std::string(")");
    }
  } else if (ctype == Coordinate::SPECTRAL) {
    const SpectralCoordinate& dcoord = dynamic_cast<const SpectralCoordinate&>(coord);

    // Get frame conversion state

    MFrequency::Types ctype;
    MEpoch epoch;
    MPosition position;
    MDirection direction;
    dcoord.getReferenceConversion(ctype, epoch, position, direction);
    std::string freqType = MFrequency::showType(ctype);

    // Get velocity state

    //
    if (doWorld) {
      // We must avoid making a unit from the String 'pixels'

      if (doVel) {
        std::string velUnit = dcoord.velocityUnit();
        std::string doppler = MDoppler::showType(dcoord.velocityDoppler());
        base = freqType + std::string(" ") + doppler + std::string(" velocity (") + velUnit + std::string(")");
      } else {
        base = freqType + std::string(" ") + axisName + std::string(" (") + nativeUnit + std::string(")");
      }
    } else {
      base = freqType + std::string(" ") + axisName + std::string(" (pixels)");
    }
    //
    if (!doAbs) {
      base = std::string("Relative ") + base;
    }
  } else if (ctype == Coordinate::STOKES) {
    base = axisName;
    if (doWorld) {
      if (!doAbs) base = std::string("Relative ") + base;
    } else {
      if (!doAbs) base = std::string("Relative ") + base + std::string(" (") + nativeUnit + std::string(")");
    }
  } else {
    base = axisName + std::string(" (") + nativeUnit + std::string(")");
    if (!doAbs) base = std::string("Relative ") + base;
  }
  return base;
}

}  // end namespace casacore
