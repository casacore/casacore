// # imageslice: extract a subimage using pixel regions
// # Copyright (C) 2008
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

#include <casacore/casa/aips.h>
#include <casacore/casa/BasicSL/String.h>
#include <casacore/casa/Inputs/Input.h>
#include <casacore/casa/Arrays/IPosition.h>

#include <casacore/images/Images/ImageOpener.h>
#include <casacore/images/Images/FITSImage.h>
#include <casacore/images/Images/MIRIADImage.h>
#include <casacore/images/Images/SubImage.h>
#include <casacore/images/Images/ImageFITSConverter.h>
#include <casacore/images/Images/ImageUtilities.h>
#include <casacore/images/Images/HDF5Image.h>

#include <string>

using namespace casacore;

int main(int argc, const char* argv[]) {
  try {
    Input inputs(1);
    inputs.create("in", "", "Input image name", "string");
    inputs.create("out", "sliced_<in>", "Output image name", "string");
    inputs.create("outregion", "",
                  "Output image region, specify start/end pairs for each axis and use -1 to use "
                  "the input image shape",
                  "Block<Int>");
    inputs.readArguments(argc, argv);

    const std::string in = inputs.getString("in");
    if (in.empty()) {
      cout << "Please specify input image name" << endl;
      exit(1);
    }

    std::string out = inputs.getString("out");
    if (out.empty()) {
      out = "sliced_" + in;
    }
    bool outisfits = downcase(out).substr(out.size() - 5) == ".fits";

    const Block<int> outregion = inputs.getIntArray("outregion");

    FITSImage::registerOpenFunction();
    MIRIADImage::registerOpenFunction();
    LatticeBase* pLatt = ImageOpener::openImage(in);
    ImageInterface<float>* pImage = dynamic_cast<ImageInterface<float>*>(pLatt);
    if (!pImage) {
      cout << "The input image must have data type Float" << endl;
      exit(1);
    }

    IPosition imshape = pImage->shape();

    if (outregion.nelements() != pImage->shape().nelements() * 2) {
      cout << "Please specify all start/end pairs for all axes" << endl;
      cout << "The shape of the image is " << imshape << endl;
      exit(1);
    }

    IPosition start(imshape);
    start = 0;
    IPosition end(imshape);
    end -= 1;
    for (unsigned int i = 0; i < outregion.nelements(); ++i) {
      if (outregion[i] > -1) {
        if (i % 2 == 0) {
          start(i / 2) = outregion[i];
        } else {
          end(i / 2) = outregion[i];
        }
      }
    }
    Slicer slice(start, end, Slicer::endIsLast);
    SubImage<float> subim(*pImage, slice);

    if (outisfits) {
      std::string errMsg;
      ImageFITSConverter::ImageToFITS(errMsg, subim, out, 128, false, false);
    } else {
      ImageInterface<float>* pim = nullptr;
      if (dynamic_cast<HDF5Image<float>*>(pImage) != nullptr) {
        pim = new HDF5Image<float>(subim.shape(), subim.coordinates(), out);
      }
      if (pim == nullptr) {
        pim = new PagedImage<float>(subim.shape(), subim.coordinates(), out);
      }
      pim->copyData(subim);
      ImageUtilities::copyMiscellaneous(*pim, subim);
      delete pim;
    }

    delete pImage;
  } catch (const AipsError& x) {
    cerr << "Exception caught:" << endl;
    cerr << x.what() << endl;
  }
}
