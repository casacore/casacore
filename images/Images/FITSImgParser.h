// # FITSImgParser.h: Class for parsing multi-extension FITS images
// # Copyright (C) 2001,2002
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

#ifndef IMAGES_FITSImgParser_H
#define IMAGES_FITSImgParser_H

#include <casacore/casa/aips.h>
#include <casacore/fits/FITS/fits.h>
#include <casacore/casa/Arrays/Vector.h>
#include <casacore/casa/BasicSL/String.h>

#include <string>

namespace casacore {  // # NAMESPACE CASACORE - BEGIN

// # Forward Declarations
class FITSExtInfo;
class HeaderDataUnit;

// <summary>
// Class for handling FITS Image extensions
// </summary>

// <use visibility=export>

// <reviewed reviewer="" date="" tests="tFITSImgParser.cc">
// </reviewed>

// <prerequisite>
//   <li> <linkto class=FITSExtInfo>FITSExtInfo</linkto>
//   <li> <linkto class=HeaderDataUnit>HeaderDataUnit</linkto>
// </prerequisite>

// <etymology>
//  This class parses through a FITS image and stores essential information
//  for each extension.
// </etymology>

// <synopsis>
// The class parses through a FITS image and extracts information
// on its extensions, e.g. the extension name and the extension version.
// It is possible to identify a certain extension and to get the its
// extension index.
//
// It is also explored whether some of the FITS extensions can be
// loaded as a quality image (data + error + mask).
// </synopsis>

// <example>
// <srcblock>
//    FITSImgParser fitsImg("in.fits");
//    uInt numHDU    = fitsImg.get_numhdu();                // get the total number of HDU's
//    uInt firstdata = fitsImg.get_firstdata_index();       // get the first HDU with data
//    String allExts = fitsImg.get_extlist_string(String("\n"));  // get a string representation of
//    all extensions String hasQual = fitsImg.has_qualityimg();            // check whether some of
//    the extensions form quality image
// </srcblock>
// </example>

// <motivation>
// Investigate and select FITS extensions
// </motivation>

// # <todo asof="2011/08/16">
// # </todo>

class FITSImgParser {
 public:
  // Construct a parser from the FITS file.
  FITSImgParser(const std::string &name);

  // Copy constructor (reference semantics).
  FITSImgParser(const FITSImgParser &other);

  // Destructor, does not much.
  ~FITSImgParser();

  // Assignment (reference semantics).
  FITSImgParser &operator=(const FITSImgParser &other);

  // Returns the name of the disk file.
  std::string fitsname(bool stripPath = false) const;

  // Identify the index of an extension.
  int get_index(const FITSExtInfo &extinfo);

  // Find an extension; return -1 if not found.
  int find_extension(const std::string &extname, const int &extversion = -1);

  // Get the index of the first extension with data.
  unsigned int get_firstdata_index(void);

  // Get the number of extensions.
  unsigned int get_numhdu(void) { return numhdu_p; };

  // Get a string representation of the extension list.
  std::string get_extlist_string(const std::string &delimiter, const std::string &qualmarker = "",
                            const std::string &fitsmarker = "", const bool &listall = true);

  // Get the flag indicating at least one quality image.
  bool has_qualityimg(void) { return qualimglist_p.size() > 0 ? true : false; };

  // Check whether the extensions named in the extension expression
  // can be loaded as a quality image.
  bool is_qualityimg(const std::string &extexpr);

  // Find all necessary access information for the extensions to be loaded
  // as a quality image.
  bool get_quality_data(const std::string &extexpr, int &data_HDU, int &error_HDU, std::string &error_type,
                        int &mask_HDU, std::string &mask_type, int &mask_value);

 private:
  std::string name_p;
  unsigned int numhdu_p;

  FITSExtInfo *extensions_p;
  Vector<std::string> qualimglist_p;

  bool hasmeasurement_p;

  static const char *storeKwords_p[];
  static const int nKwords_p;

  // Setup the object (used by constructors).
  void setup(void);

  // Get the information on an extension.
  void process_extension(HeaderDataUnit *h, const unsigned int &extindex);

  // Extract the list of extensions from the extension expression.
  bool get_extlist(const std::string &extexpr, Vector<std::string> &extlist);

  // Get the first extension with HDU type "data" from the
  // list of indices. Returns "-1" if there is none.
  int get_dataindex(const Vector<int> &extindex);

  // Get the error extension name for the given data extension.
  std::string get_errorext(const int &ext_index);

  // Get the mask extension name for the given data extension.
  std::string get_maskext(const int &ext_index);

  // Check the keywords with fixed values
  bool confirm_fix_keywords(const int &ext_index);

  // Check whether the extension has a certain HDU type.
  bool index_is_HDUtype(const int &ext_index, const std::string &hdutype);

  // Find and store all set of extensions
  // that can be loaded as a quality image.
  bool find_qualimgs(void);
};

// class FitsKeywordList;

// <summary>
// Class for storing FITS Image extension information
// </summary>

// <use visibility=export>

// <reviewed reviewer="" date="" tests="tFITSImgParser.cc">
// </reviewed>

// <prerequisite>
// </prerequisite>

// <etymology>
// The class stores the essential information on a FITS
// image extension.
// </etymology>

// <synopsis>
// The class stores the essential information on a FITS image extension,
// which is the FITS file name, the extension name, the extension version,
// the index within the FITS file.
// </synopsis>
//
// <example>
// <srcblock>
//    FITSImgParser fitsImg("in.fits");
//    FITSExtInfo extinfo("in.fits", 0, "SCI", 1, true);
//    Int index = fitsImg.get_index(extinfo);              // get the index of extension "[SCI, 1]"
// </srcblock>
// </example>
//
// <motivation>
// Helper class for accessing multi-extension FITS files.
// </motivation>
//
// # <todo asof="2011/02/17">
// # </todo>
class FITSExtInfo {
 public:
  // Construct the object
  FITSExtInfo(const std::string &name, const unsigned int &extindex, const std::string &extname,
              const int &extversion, const bool &hasdata);

  // Construct the object
  FITSExtInfo() { FITSExtInfo("", 0, "", 0, false); };

  // Copy constructor (reference semantics)
  FITSExtInfo(const FITSExtInfo &other);

  // Destructor does nothing.
  ~FITSExtInfo();

  // Assignment (reference semantics).
  FITSExtInfo &operator=(const FITSExtInfo &other);

  // Relational operator.
  bool operator==(const FITSExtInfo &extinfo);

  // All extension information as a string.
  std::string get_extexpr(void);

  // Return the extension name.
  std::string get_extname(void) { return extname_p; };

  // Return the extension version.
  int get_extversion(void) { return extversion_p; };

  // Return whether there is data.
  bool has_data(void) { return hasdata_p; };

  // Add a list of keywords.
  void add_kwlist(FitsKeywordList &kwlist);

  // Return a keyword.
  FitsKeyword *get_keyword(const std::string kname) { return kwlist_p(kname.c_str()); };

 private:
  std::string name_p;
  unsigned int extindex_p;
  std::string extname_p;
  int extversion_p;
  bool hasdata_p;
  FitsKeywordList kwlist_p;
};

}  // namespace casacore

#endif
