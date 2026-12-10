// # tStokesCoordinate.cc: Test program for StokesCoordinate
// # Copyright (C) 1998,1999,2000,2001,2003,2004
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
// #

#include <casacore/casa/Arrays/Vector.h>
#include <casacore/casa/Arrays/Matrix.h>
#include <casacore/casa/Arrays/ArrayLogical.h>
#include <casacore/casa/Arrays/ArrayMath.h>
#include <casacore/casa/BasicMath/Math.h>
#include <casacore/coordinates/Coordinates/StokesCoordinate.h>
#include <casacore/casa/Exceptions/Error.h>
#include <casacore/tables/Tables/TableRecord.h>
#include <casacore/casa/Utilities/Assert.h>

#include <casacore/casa/iostream.h>
#include <casacore/casa/namespace.h>

#include <string>

StokesCoordinate makeCoordinate(Vector<int>& whichStokes, Vector<std::string>& stokesStrings);

void doit(StokesCoordinate& lc, const Vector<int>& whichStokes);

void doit2(StokesCoordinate& lc, const Vector<int>& whichStokes);

void doit3(StokesCoordinate& lc, const Vector<int>& whichStokes,
           const Vector<std::string>& stokesStrings);

void doit4(StokesCoordinate& lc);

void doit5();

int main() {
  try {
    Vector<int> whichStokes;
    Vector<std::string> stokesStrings;

    // Constructors

    {
      StokesCoordinate lc = makeCoordinate(whichStokes, stokesStrings);
    }

    // Test near function

    {
      StokesCoordinate lc = makeCoordinate(whichStokes, stokesStrings);
      StokesCoordinate lc2 = makeCoordinate(whichStokes, stokesStrings);
      if (!lc.near(lc2)) {
        throw(AipsError("Failed near test 1"));
      }
      Vector<int> excludeAxes(1, 0);
      if (!lc.near(lc2, excludeAxes)) {
        throw(AipsError("Failed near test 2"));
      }
    }

    // Test the rest

    {
      StokesCoordinate lc = makeCoordinate(whichStokes, stokesStrings);
      doit(lc, whichStokes);
      doit2(lc, whichStokes);
    }
    {
      StokesCoordinate lc = makeCoordinate(whichStokes, stokesStrings);
      doit3(lc, whichStokes, stokesStrings);
    }
    {
      StokesCoordinate lc = makeCoordinate(whichStokes, stokesStrings);
      doit4(lc);
    }
    {
      doit5();
    }
    {
      Vector<int> stokesInts(4);
      stokesInts[0] = (int)Stokes::V;
      stokesInts[1] = (int)Stokes::LL;
      stokesInts[2] = (int)Stokes::XY;
      stokesInts[3] = (int)Stokes::Q;
      StokesCoordinate coord(stokesInts);
      Vector<std::string> stokesStrings = coord.stokesStrings();
      Vector<std::string> expec(4);
      expec[0] = "V";
      expec[1] = "LL";
      expec[2] = "XY";
      expec[3] = "Q";
      AlwaysAssert(allTrue(stokesStrings == expec), AipsError);
    }

  } catch (const std::exception& x) {
    cerr << "aipserror: error " << x.what() << endl;
    return (1);
  }

  cout << "ok" << endl;
  return (0);
}

StokesCoordinate makeCoordinate(Vector<int>& whichStokes, Vector<std::string>& stokesStrings) {
  //
  // Choose random and silly collection of Stokeseses

  whichStokes.resize(5);
  whichStokes(0) = Stokes::Q;
  whichStokes(1) = Stokes::RL;
  whichStokes(2) = Stokes::YY;
  whichStokes(3) = Stokes::RY;
  whichStokes(4) = Stokes::QQ;
  //
  stokesStrings.resize(5);
  stokesStrings(0) = "Q";
  stokesStrings(1) = "RL";
  stokesStrings(2) = "YY";
  stokesStrings(3) = "RY";
  stokesStrings(4) = "QQ";
  //
  return StokesCoordinate(whichStokes);
}

void doit(StokesCoordinate& lc, const Vector<int>& whichStokes) {
  // Test copy constructor

  {
    StokesCoordinate lc2(lc);
    if (!lc.near(lc2)) {
      throw(AipsError("Failed copy constructor test"));
    }
  }

  // Test assignment

  {
    Vector<int> whichStokes2(1);
    whichStokes2(0) = Stokes::I;
    StokesCoordinate lc2 = StokesCoordinate(whichStokes2);
    lc2 = lc;
    if (!lc.near(lc2)) {
      throw(AipsError("Failed assignment test"));
    }
  }

  // Test member functions

  if (lc.type() != Coordinate::STOKES) {
    throw(AipsError("Failed type test"));
  }
  if (lc.showType() != "Stokes") {
    throw(AipsError("Failed showType test"));
  }
  //
  if (lc.nPixelAxes() != 1) {
    throw(AipsError("Failed nPixelAxes test"));
  }
  //
  if (lc.nWorldAxes() != 1) {
    throw(AipsError("Failed nWorldAxes test"));
  }
  //
  Vector<std::string> axisNames(1);
  axisNames(0) = "Stokes";
  if (!allEQ(axisNames, lc.worldAxisNames())) {
    throw(AipsError("Failed world axis name recovery test"));
  }
  axisNames(0) = "Horsies";
  if (!lc.setWorldAxisNames(axisNames)) {
    throw(AipsError(std::string("Failed to set world axis name because") + lc.errorMessage()));
  }
  if (!allEQ(axisNames, lc.worldAxisNames())) {
    throw(AipsError("Failed axis name set/recovery test"));
  }
  //
  // There is no unit we can set
  //
  Vector<std::string> axisUnits(1);
  axisUnits(0) = "";
  if (!allEQ(axisUnits, lc.worldAxisUnits())) {
    throw(AipsError("Failed world axis units recovery test"));
  }
  if (!lc.setWorldAxisUnits(axisUnits)) {
    throw(AipsError(std::string("Failed to set world axis units because ") + lc.errorMessage()));
  }
  if (!allEQ(axisUnits, lc.worldAxisUnits())) {
    throw(AipsError("Failed world axis units set/recovery test"));
  }
  //
  if (!allEQ(whichStokes, lc.stokes())) {
    throw(AipsError("Failed Stokes recovery test"));
  }
  //
  // Test record saving
  //
  TableRecord rec;
  if (!lc.save(rec, "Stokes")) {
    throw(AipsError("Coordinate saving to Record failed"));
  }
  StokesCoordinate* plc = StokesCoordinate::restore(rec, "Stokes");
  if (!plc->near(lc, 1e-6)) {
    throw(AipsError("Coordinate reflection through record interface failed"));
  }
  delete plc;

  //
  // Test clone
  //
  Coordinate* plc2 = lc.clone();
  if (!plc2->near(lc, 1e-6)) {
    throw(AipsError("Clone function failed"));
  }
  delete plc2;
}

void doit2(StokesCoordinate& lc, const Vector<int>& whichStokes) {
  Vector<double> crval(1);
  crval(0) = double(whichStokes(0));
  if (!allEQ(crval, lc.referenceValue())) {
    throw(AipsError("Failed reference value recovery test"));
  }
  //
  Vector<double> cdelt(1);
  cdelt(0) = 1.0;
  if (!allEQ(cdelt, lc.increment())) {
    throw(AipsError("Failed increment recovery test"));
  }
  //
  Vector<double> crpix(1);
  crpix(0) = 0.0;
  if (!allEQ(crpix, lc.referencePixel())) {
    throw(AipsError("Failed reference pixel recovery test"));
  }
  //
  Matrix<double> xform(1, 1);
  xform(0, 0) = 1.0;
  if (!allEQ(xform, lc.linearTransform())) {
    throw(AipsError("Failed Stokes transform recovery test"));
  }
  //
  Vector<double> oldRefVal = lc.referenceValue();
  Vector<double> oldIncr = lc.increment();
  Vector<double> oldRefPix = lc.referencePixel();
  Matrix<double> oldLinTr = lc.linearTransform();

  crval(0) = 111.1;
  if (!lc.setReferenceValue(crval)) {
    throw(AipsError(std::string("Failed to set reference value because") + lc.errorMessage()));
  }
  if (!allEQ(oldRefVal, lc.referenceValue())) {
    throw(AipsError("Failed reference value set/recovery test"));
  }
  //
  cdelt(0) = -10.3;
  if (!lc.setIncrement(cdelt)) {
    throw(AipsError(std::string("Failed to set increment because") + lc.errorMessage()));
  }
  if (!allEQ(oldIncr, lc.increment())) {
    throw(AipsError("Failed increment set/recovery test"));
  }
  //
  crpix(0) = 23.0;
  if (!lc.setReferencePixel(crpix)) {
    throw(AipsError(std::string("Failed to set reference pixel because") + lc.errorMessage()));
  }
  if (!allEQ(oldRefPix, lc.referencePixel())) {
    throw(AipsError("Failed reference pixel set/recovery test"));
  }
  //
  xform.diagonal() = -2.0;
  if (!lc.setLinearTransform(xform)) {
    throw(AipsError(std::string("Failed to set linear transform because") + lc.errorMessage()));
  }
  if (!allEQ(oldLinTr, lc.linearTransform())) {
    throw(AipsError("Failed linear transform set/recovery test"));
  }
}

void doit3(StokesCoordinate& lc, const Vector<int>& whichStokes,
           const Vector<std::string>& stokesStrings) {
  //
  // Test conversion
  //
  Vector<double> pixel(1), world;
  pixel(0) = lc.referencePixel()(0);
  if (!lc.toWorld(world, pixel)) {
    throw(AipsError(std::string("toWorld conversion failed because ") + lc.errorMessage()));
  }
  //
  Vector<double> pixel2(1);
  if (!lc.toPixel(pixel2, world)) {
    throw(AipsError(std::string("toPixel conversion failed because ") + lc.errorMessage()));
  }
  if (!allNear(pixel2, pixel, 1e-6)) {
    throw(AipsError("Coordinate conversion reflection 1 failed"));
  }
  //
  world(0) = -10000.0;
  if (lc.toPixel(pixel2, world)) {
    throw(AipsError(std::string("toPixel succeeded unexpectedly")));
  } else {
    //      cout << "Failed as expected with" << lc.errorMessage() << endl;
  }
  //
  int pixel3;
  for (int i = 0; i < int(whichStokes.nelements()); i++) {
    Stokes::StokesTypes sType = Stokes::type(lc.stokes()(i));
    Stokes::StokesTypes sType2;
    if (!lc.toPixel(pixel3, sType)) {
      throw(AipsError(std::string("toPixel conversion failed because ") + lc.errorMessage()));
    }
    if (!lc.toWorld(sType2, pixel3)) {
      throw(AipsError(std::string("toWorld conversion failed because ") + lc.errorMessage()));
    }
    if (sType != sType2) {
      throw(AipsError(std::string("coordinate conversion and reflection failed because ") +
                      lc.errorMessage()));
    }
    //
    double w = StokesCoordinate::toWorld(sType);
    sType2 = StokesCoordinate::toWorld(w);
    if (sType != sType2) {
      throw(AipsError(std::string("coordinate conversion and reflection failed because ") +
                      lc.errorMessage()));
    }
  }
  //
  // Formatting
  //
  std::string unit;
  for (unsigned int i = 0; i < whichStokes.nelements(); i++) {
    pixel(0) = i;
    if (!lc.toWorld(world, pixel)) {
      throw(AipsError(std::string("toWorld conversion failed because ") + lc.errorMessage()));
    }
    //
    std::string str = lc.format(unit, Coordinate::FIXED, world(0), 0, true, true, 4);
    if (str != stokesStrings(i)) {
      throw(AipsError(std::string("formatting failed")));
    }
  }
}

void doit4(StokesCoordinate& lc) {
  Vector<bool> axes(lc.nWorldAxes(), true);
  Vector<int> shape(lc.nPixelAxes(), 10);
  bool failed = false;
  Coordinate* pC = nullptr;
  try {
    pC = lc.makeFourierCoordinate(axes, shape);
  } catch (std::exception& x) {
    failed = true;
  }
  if (!failed) {
    throw(AipsError("Failed to induce forced error (1) in makeFourierCoordinate"));
  }
  delete pC;
}

void doit5() {
  // Test setStokes

  {
    Vector<int> stokes(1);
    stokes(0) = Stokes::I;
    Vector<std::string> stokesStrings(1);
    stokesStrings(0) = std::string("I");
    StokesCoordinate lc(stokes);
    //
    stokes.resize(2);
    stokesStrings.resize(2);
    stokes(0) = Stokes::Q;
    stokes(1) = Stokes::XX;
    stokesStrings(0) = std::string("Q");
    stokesStrings(1) = std::string("XX");
    lc.setStokes(stokes);
    //
    Vector<int> stokes2 = lc.stokes();
    AlwaysAssert(stokes2.nelements() == 2, AipsError);
    AlwaysAssert(Stokes::type(stokes2(0)) == Stokes::Q, AipsError);
    AlwaysAssert(Stokes::type(stokes2(1)) == Stokes::XX, AipsError);
    //
    doit(lc, stokes);
    doit3(lc, stokes, stokesStrings);
  }
}
