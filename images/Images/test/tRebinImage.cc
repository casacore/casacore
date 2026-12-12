// # tRebinImage.cc: This program tests RebinImage
// # Copyright (C) 2001,2002,2004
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

// # Includes
#include <casacore/casa/Inputs/Input.h>
#include <casacore/casa/Containers/Block.h>
#include <casacore/coordinates/Coordinates/CoordinateSystem.h>
#include <casacore/coordinates/Coordinates/CoordinateUtil.h>
#include <casacore/images/Images/TempImage.h>
#include <casacore/images/Images/SubImage.h>
#include <casacore/images/Images/PagedImage.h>
#include <casacore/images/Images/RebinImage.h>
#include <casacore/images/Regions/ImageRegion.h>
#include <casacore/lattices/Lattices/TiledShape.h>
#include <casacore/lattices/Lattices/LatticeUtilities.h>
#include <casacore/casa/Logging/LogIO.h>
#include <casacore/casa/Utilities/Assert.h>
#include <casacore/casa/iostream.h>

#include <casacore/casa/namespace.h>

#include <string>
int main(int argc, const char* argv[]) {
  try {
    Input inputs(1);
    inputs.version("$Revision$");

    // Get inputs

    inputs.create("in", "", "Input image name");
    inputs.create("factors", "-10", "factors");
    inputs.create("save", "False", "Save output ?");
    inputs.create("shape", "-10", "Shape");
    inputs.readArguments(argc, argv);
    const std::string in = inputs.getString("in");
    const bool save = inputs.getBool("save");
    const Block<int> factorsU(inputs.getIntArray("factors"));
    const Block<int> shapeU(inputs.getIntArray("shape"));
    //
    int maxMBInMemory = -1;
    ImageInterface<float>* pIm = nullptr;

    IPosition shapeIn;
    if (in.empty()) {
      if (shapeU.nelements() > 0) {
        if (shapeU.nelements() == 1 && shapeU[0] == -10) {
          shapeIn = IPosition(2, 32, 32);
        } else {
          shapeIn.resize(shapeU.nelements());
          for (unsigned int i = 0; i < shapeIn.nelements(); i++) shapeIn(i) = shapeU[i];
        }
      }
      //
      TiledShape shape2(shapeIn);
      CoordinateSystem cSys = CoordinateUtil::makeCoordinateSystem(shapeIn, false);
      //
      pIm = new TempImage<float>(shape2, cSys, maxMBInMemory);
      pIm->set(1.0);
      //
      TempLattice<bool> inMask(shape2, maxMBInMemory);
      inMask.set(true);
      TempImage<float>* pTemp = dynamic_cast<TempImage<float>*>(pIm);
      pTemp->attachMask(inMask);
    } else {
      pIm = new PagedImage<float>(in);
      shapeIn = pIm->shape();
    }
    //
    IPosition factors(pIm->ndim(), 1);
    if (factorsU.nelements() > 0) {
      if (factorsU.nelements() == 1 && factorsU[0] == -10) {
        factors = 2;
      } else {
        factors.resize(factorsU.nelements());
        for (unsigned int i = 0; i < factors.nelements(); i++) factors(i) = factorsU[i];
      }
    }
    //
    RebinImage<float> rebinner(*pIm, factors);
    IPosition shapeOut = rebinner.shape();
    cerr << "factors = " << factors << endl;
    cerr << "shapeIn, shapeOut = " << shapeIn << shapeOut << endl;
    CoordinateSystem cSysOut = rebinner.coordinates();
    //
    {
      ImageInterface<float>* pImOut = nullptr;
      if (save) {
        pImOut = new PagedImage<float>(shapeOut, cSysOut, std::string("outFile"));
      } else {
        pImOut = new TempImage<float>(shapeOut, cSysOut, maxMBInMemory);
      }
      cerr << "Nice shapes = " << rebinner.niceCursorShape() << pImOut->niceCursorShape() << endl;
      std::string maskName = pImOut->makeUniqueRegionName(std::string("mask"), 0);
      pImOut->makeMask(maskName, true, true, true, true);

      // Do it

      LogIO os(LogOrigin("tRebinImage", __FUNCTION__, WHERE));
      LatticeUtilities::copyDataAndMask(os, *pImOut, rebinner, false);
      delete pImOut;
    }
    {
      // verify a spectral axis cannot be regridded if the image has multiple beams
      CoordinateSystem csys = CoordinateUtil::defaultCoords3D();
      TiledShape ts(IPosition(3, 10, 10, 10));
      TempImage<float> image(ts, csys);
      ImageInfo info = image.imageInfo();
      info.setAllBeams(
          10, 1, GaussianBeam(Quantity(4, "arcsec"), Quantity(2, "arcsec"), Quantity(0, "deg")));
      cout << "has multip beams " << info.hasMultipleBeams() << endl;
      image.setImageInfo(info);

      // rebin non spectral axes should work
      IPosition axes(3, 2, 2, 1);
      RebinImage<float> rb(image, axes);
      axes[2] = 2;
      bool exception = false;
      try {
        RebinImage<float> rb1(image, axes);
      } catch (std::exception& x) {
        cout << "Exception thrown as expected: " << x.what() << endl;
        exception = true;
      }
      AlwaysAssert(exception, AipsError);
    }
    delete pIm;

  } catch (std::exception& x) {
    cerr << "aipserror: error " << x.what() << endl;
    cout << "FAIL" << endl;
    return 1;
  }

  cout << "OK" << endl;
  return 0;
}
