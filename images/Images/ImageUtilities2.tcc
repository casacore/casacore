// # ImageUtilities2.tcc:  Implement templates functions
// # Copyright (C) 1996,1997,1998,1999,2000,2001,2002,2003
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

#ifndef IMAGES_IMAGEUTILITIES2_TCC
#define IMAGES_IMAGEUTILITIES2_TCC

#include <casacore/images/Images/ImageUtilities.h>

#include <casacore/casa/Arrays/MaskedArray.h>
#include <casacore/coordinates/Coordinates/CoordinateSystem.h>
#include <casacore/coordinates/Coordinates/LinearCoordinate.h>
#include <casacore/coordinates/Coordinates/SpectralCoordinate.h>
#include <casacore/coordinates/Coordinates/TabularCoordinate.h>
#include <casacore/casa/Exceptions/Error.h>
#include <casacore/images/Images/FITSImage.h>
#include <casacore/images/Images/ImageInterface.h>
#include <casacore/images/Images/ImageOpener.h>
#include <casacore/images/Images/MIRIADImage.h>
#include <casacore/images/Images/PagedImage.h>
#include <casacore/images/Images/SubImage.h>
#include <casacore/images/Images/TempImage.h>
#include <casacore/images/Images/RebinImage.h>
#include <casacore/lattices/Lattices/TiledShape.h>
#include <casacore/lattices/Lattices/TempLattice.h>
#include <casacore/casa/Utilities/Assert.h>
#include <casacore/tables/LogTables/NewFile.h>

#include <string>

namespace casacore {  // # NAMESPACE CASACORE - BEGIN

template <typename T>
void ImageUtilities::addDegenerateAxes(LogIO& os, std::unique_ptr<ImageInterface<T>>& outImage,
                                       const ImageInterface<T>& inImage, const std::string& outFile,
                                       bool direction, bool spectral, const std::string& stokes,
                                       bool linear, bool tabular, bool overwrite, bool silent) {
  // Verify output file
  if (!overwrite && !outFile.empty()) {
    NewFile validfile;
    std::string errmsg;
    if (!validfile.valueOK(outFile, errmsg)) {
      ThrowCc(errmsg);
    }
  }
  IPosition shape = inImage.shape();
  CoordinateSystem cSys = inImage.coordinates();
  IPosition keepAxes = IPosition::makeAxisPath(shape.nelements());

  unsigned int nExtra =
      CoordinateUtil::addAxes(cSys, direction, spectral, stokes, linear, tabular, silent);

  if (nExtra > 0) {
    unsigned int n = shape.nelements();
    shape.resize(n + nExtra, true);
    for (unsigned int i = 0; i < nExtra; i++) {
      shape(n + i) = 1;
    }
  }

  if (outFile.empty()) {
    os << LogIO::NORMAL << "Creating (temp)image of shape " << shape << LogIO::POST;
    outImage.reset(new TempImage<T>(shape, cSys));
  } else {
    os << LogIO::NORMAL << "Creating image '" << outFile << "' of shape " << shape << LogIO::POST;
    outImage.reset(new PagedImage<T>(shape, cSys, outFile));
  }
  ImageInterface<T>* pOutImage = outImage.get();

  // Generate output masks

  Vector<std::string> maskNames = inImage.regionNames(RegionHandler::Masks);
  const unsigned int nMasks = maskNames.nelements();
  if (nMasks > 0) {
    for (unsigned int i = 0; i < nMasks; i++) {
      pOutImage->makeMask(maskNames(i), true, false, true);
    }
  }
  pOutImage->setDefaultMask(inImage.getDefaultMask());

  // Generate SubImage to copy the data into

  AxesSpecifier axesSpecifier(keepAxes);
  SubImage<T> subImage(*pOutImage, true, axesSpecifier);

  // Copy masks (directly, can't do via SubImage)
  if (nMasks > 0) {
    for (unsigned int i = 0; i < nMasks; i++) {
      ImageUtilities::copyMask(*pOutImage, inImage, maskNames(i), maskNames(i), axesSpecifier);
    }
  }
  subImage.copyData(inImage);
  ImageUtilities::copyMiscellaneous(*pOutImage, inImage);
}

template <typename T, typename U>
void ImageUtilities::copyMiscellaneous(ImageInterface<T>& out, const ImageInterface<U>& in,
                                       bool copyImageInfo) {
  out.setMiscInfo(in.miscInfo());
  if (copyImageInfo) {
    out.setImageInfo(in.imageInfo());
  }
  out.setUnits(in.units());
  try {
    out.appendLog(in.logger());
  } catch (const AipsError& x) {
    LogIO log(LogOrigin("ImageUtilities", __func__, WHERE));
    log << LogIO::WARN << "Error copying image history: " << x.getMesg() << LogIO::POST;
  }
  copyAttributes(out.attrHandler(true), in.roAttrHandler());
}

template <typename T>
void ImageUtilities::bin(MaskedArray<T>& out, Coordinate& coordOut, const MaskedArray<T>& in,
                         const Coordinate& coordIn, unsigned int axis, unsigned int bin) {
  // Check

  AlwaysAssert(coordIn.nPixelAxes() == 1 && coordIn.nWorldAxes() == 1, AipsError);
  AlwaysAssert(coordOut.nPixelAxes() == 1 && coordOut.nWorldAxes() == 1, AipsError);
  //
  AlwaysAssert(coordIn.type() == coordOut.type(), AipsError);
  Coordinate::Type type = coordIn.type();
  AlwaysAssert(
      type == Coordinate::LINEAR || type == Coordinate::SPECTRAL || type == Coordinate::TABULAR,
      AipsError);
  //
  const IPosition shapeIn = in.shape();
  const unsigned int nDim = shapeIn.nelements();
  AlwaysAssert(axis < nDim, AipsError);

  // Create CS

  CoordinateSystem cSysIn;
  LinearCoordinate linCoord;
  for (unsigned int i = 0; i < nDim; i++) {
    if (i == axis) {
      cSysIn.addCoordinate(coordIn);
    } else {
      cSysIn.addCoordinate(linCoord);
    }
  }

  // Make Image

  TiledShape tShapeIn(shapeIn);
  TempImage<T> im(tShapeIn, cSysIn);

  // Set data

  im.put(in.getArray());
  TempLattice<bool> pixelMask(shapeIn);
  pixelMask.put(in.getMask());
  im.attachMask(pixelMask);

  // Create binner

  IPosition factors(nDim, 1);
  factors(axis) = bin;
  RebinImage<T> binIm(im, factors);

  // Assign output MA

  MaskedArray<T> tmp(binIm.get(), binIm.getMask());
  out = tmp;

  // Handle coordinate.

  const CoordinateSystem cSysOut = binIm.coordinates();
  if (type == Coordinate::LINEAR) {
    const LinearCoordinate& cIn = cSysOut.linearCoordinate(axis);
    LinearCoordinate& cOut = dynamic_cast<LinearCoordinate&>(coordOut);
    cOut = cIn;
  } else if (type == Coordinate::SPECTRAL) {
    const SpectralCoordinate& cIn = cSysOut.spectralCoordinate(axis);
    SpectralCoordinate& cOut = dynamic_cast<SpectralCoordinate&>(coordOut);
    cOut = cIn;
  } else if (type == Coordinate::TABULAR) {
    const TabularCoordinate& cIn = cSysOut.tabularCoordinate(axis);
    TabularCoordinate& cOut = dynamic_cast<TabularCoordinate&>(coordOut);
    cOut = cIn;
  }
}

template <typename T, typename U>
void ImageUtilities::copyMask(ImageInterface<T>& out, const ImageInterface<U>& in,
                              const std::string& maskOut, const std::string& maskIn,
                              const AxesSpecifier outSpec) {
  //
  // Because you can't write to the mask of a SubImage, we pass
  // in an AxesSpecifier to be applied to the output mask.
  // In this way the dimensionality of in and out can be made
  // the same.
  //
  // Get masks

  ImageRegion iRIn = in.getRegion(maskIn, RegionHandler::Masks);
  const LCRegion& regionIn = iRIn.asMask();

  ImageRegion iROut = out.getRegion(maskOut, RegionHandler::Masks);
  LCRegion& regionOut = iROut.asMask();
  SubLattice<bool> subRegionOut(regionOut, true, outSpec);

  // Copy

  LatticeIterator<bool> maskIter(subRegionOut);
  for (maskIter.reset(); !maskIter.atEnd(); maskIter++) {
    subRegionOut.putSlice(regionIn.getSlice(maskIter.position(), maskIter.cursorShape()),
                          maskIter.position());
  }
}

template <typename T>
void ImageUtilities::openImage(ImageInterface<T>*& pImage, const std::string& fileName) {
  ThrowIf(fileName.empty(), "The image filename is empty");
  File file(fileName);
  ThrowIf(!file.exists(), "File '" + fileName + "' does not exist");
  FITSImage::registerOpenFunction();
  MIRIADImage::registerOpenFunction();
  LatticeBase* lattPtr = ImageOpener::openImage(fileName);
  ThrowIf(!lattPtr, "Image " + fileName + " cannot be opened; its type is unknown");
  if (lattPtr->dataType() != whatType<T>()) {
    delete lattPtr;
    ThrowCc("Logic Error: " + fileName +
            " has a different data type than the data type of the requested object");
  }
  pImage = dynamic_cast<ImageInterface<T>*>(lattPtr);
  if (pImage == nullptr) {
    delete lattPtr;
    ThrowCc(
        "Unrecognized image data type, "
        "presently only Float and Complex images are supported");
  }
}

template <typename T>
void ImageUtilities::openImage(std::unique_ptr<ImageInterface<T>>& image,
                               const std::string& fileName) {
  ImageInterface<T>* p = nullptr;
  ImageUtilities::openImage(p, fileName);
  image.reset(p);
}

template <typename T>
std::shared_ptr<ImageInterface<T>> ImageUtilities::openImage(const std::string& fileName) {
  ImageInterface<T>* p = nullptr;
  ImageUtilities::openImage(p, fileName);
  return std::shared_ptr<ImageInterface<T>>(p);
}

}  // namespace casacore

#endif
