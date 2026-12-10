// # MSFitsIDI.h: Convert FITS-IDI data to MS format
// # Copyright (C) 1996,1997,1998,1999,2001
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

#ifndef MS_MSFITSIDI_H
#define MS_MSFITSIDI_H

#include <casacore/casa/aips.h>
#include <casacore/fits/FITS/fits.h>
#include <casacore/casa/BasicSL/String.h>
#include <casacore/ms/MeasurementSets/MeasurementSet.h>
#include <casacore/casa/OS/Path.h>
#include <casacore/casa/Arrays/Vector.h>

#include <string>

namespace casacore {  // # NAMESPACE CASACORE - BEGIN

// <summary>
// MSFitsIDI: Convert FITS-IDI data to MS format
// </summary>

// <use visibility=export>

// <reviewed reviewer="" date="" tests="" demos="">

// <prerequisite>
//   <li> <linkto class="MeasurementSet">MeasurementSet</linkto> module
// </prerequisite>
//
// <etymology>
// From "MS" and "FITS-IDI
// </etymology>
//
// <synopsis>
// The MSFitsIDI class converts FITS-IDI data, on tape or disk,
// to MeasurementSet (MS) format.
// </etymology>
//
// <example>
// <srcblock>
// </srcblock>
// </example>
//
// <motivation>
// Encapsulate all FITS-IDI to MS conversion capabilities.
// </motivation>
//
// <todo asof="01/03/15">
// (i) General input filtering.
// (ii) VLBA digital correlator corrections
// (iii) Convert all sub-tables
// </todo>

class MSFitsIDI {
 public:
  // Construct from a tape device name and MS output file name
  MSFitsIDI(const Path& tapeDevice, const std::string& msOut, const bool& overWrite,
            const int& obsType = 0);

  // Construct from an input file name and an MS output file name
  MSFitsIDI(const std::string& inFile, const std::string& msOut, const bool& overWrite,
            const int& obsType = 0);

  // Destructor
  ~MSFitsIDI();

  // Set which files are selected (1-rel; for tape-based data)
  void selectFiles(const Vector<int>& files);

  // Convert the FITS-IDI data to MS format
  bool fillMS();

 protected:
  // Initialization (called by all constructors)
  void init(const std::string& dataSource, const FITS::FitsDevice& deviceType, const std::string& msOut,
            const bool& overWrite, const int& obsType);

  // Read and process a FITS-IDI file
  void readFITSFile(bool& atEnd);

 private:
  // Data source and device type
  std::string itsDataSource;
  FITS::FitsDevice itsDeviceType;

  // MS, status and write options
  std::string itsMSOut;
  bool itsMSExists;
  int itsObsType;  // 0=standard, 1=fastmosaic, requiring small tiles in the measurement set

  // Selected file numbers (1-relative)
  Vector<int> itsSelectedFiles;
  bool itsAllFilesSelected;
};

}  // namespace casacore

#endif
