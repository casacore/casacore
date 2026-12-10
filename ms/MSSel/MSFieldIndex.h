// # MSFieldIndex: index or lookup in a MeasurementSet FIELD subtable
// # Copyright (C) 2000,2001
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

#ifndef MS_MSFIELDINDEX_H
#define MS_MSFIELDINDEX_H

// # includes
#include <casacore/casa/aips.h>
#include <casacore/ms/MeasurementSets/MSField.h>
#include <casacore/ms/MSSel/MSSelectionError.h>
#include <casacore/ms/MeasurementSets/MSFieldColumns.h>
#include <casacore/casa/Arrays/Vector.h>
#include <casacore/casa/BasicSL/String.h>

#include <string>

namespace casacore {  // # NAMESPACE CASACORE - BEGIN

// # forward declarations

// <summary>
// Class to handle lookup or indexing into a MS FIELD subtable
// </summary>

// <use visibility=export>
//
// <reviewed reviewer="" date="yyyy/mm/dd" tests="" demos="">
// </reviewed>

// <prerequisite>
//   <li> MeasurementSet
//   <li> MSField
// </prerequisite>
//
// <etymology>
// From "MeasurementSet", "FIELD subtable" and "index".
// </etymology>
//
// <synopsis>
// This class provides lookup and indexing into an MS FIELD
// subtable. These services include returning rows numbers
// (which for the FIELD subtable are FIELD_ID's) associated
// with specific data in the subtable.
// </synopsis>
//
// <example>
// </example>
//
// <motivation>
// Collect together all subtable indexing and lookup for the
// FIELD subtable, for encapsulation and efficiency.
// </motivation>
//
// <thrown>
//    <li>
//    <li>
// </thrown>
//

class MSFieldIndex {
 public:
  // Construct from an MS FIELD subtable
  MSFieldIndex(const MSField& field);

  // Null destructor
  virtual ~MSFieldIndex() {}

  // Look up a single name in FIELD.NAME or FIELD.CODE
  Vector<int> matchFieldNameOrCode(const std::string& name);
  // Look up FIELD_ID's for a given field name, or set of field names
  Vector<int> matchFieldName(const std::string& name);
  Vector<int> matchFieldName(const Vector<std::string>& names);

  // ADD for file name wildcard selection
  Vector<int> matchSubFieldName(const std::string& name);

  // Look up FIELD_ID's for a given pattern/regex for source name/code
  Vector<int> matchFieldRegexOrPattern(const std::string& pattern, const bool regex = false);
  Vector<int> matchFieldNameRegexOrPattern(const std::string& pattern, const bool regex = false);
  Vector<int> matchFieldCodeRegexOrPattern(const std::string& pattern, const bool regex = false);
  // Look up FIELD_ID's for a given source id
  Vector<int> matchSourceId(const int& sourceId);
  Vector<int> matchSourceId(const Vector<int>& sourceIds);
  void matchIdAgainstNames(Vector<int>& ids);
  Vector<int> validateIndices(const Vector<int>& sourceIds);

  // Add for field code selection
  Vector<int> matchFieldCode(const std::string& code);

  Vector<int> maskFieldIDs(const Vector<int>& ids);

  Vector<int> matchFieldIDLT(const int n);
  Vector<int> matchFieldIDGT(const int n);
  Vector<int> matchFieldIDGTAndLT(const int n0, const int n1);

 private:
  // Disallow null constructor
  MSFieldIndex();

  // FIELD subtable column accessor
  MSFieldColumns msFieldCols_p;

  // Vector cache of field id's
  Vector<int> fieldIds_p;
  int nrows_p;
};

}  // namespace casacore

#endif
