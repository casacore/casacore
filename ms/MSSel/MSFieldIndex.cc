// # MSFieldIndex.cc: implementation of MSFieldIndex.h
// # Copyright (C) 2000,2001,2002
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

#include <casacore/ms/MSSel/MSFieldIndex.h>
#include <casacore/casa/BasicSL/String.h>
#include <casacore/ms/MSSel/MSSelectionError.h>
#include <casacore/casa/Arrays/MaskedArray.h>
#include <casacore/casa/Arrays/ArrayMath.h>
#include <casacore/casa/Arrays/ArrayLogical.h>
#include <casacore/casa/Arrays/ArrayUtil.h>
#include <casacore/casa/Utilities/Regex.h>
#include <casacore/ms/MSSel/MSSelectionTools.h>

#include <string>
// #include <casacore/casa/Logging/LogIO.h>
namespace casacore {  // # NAMESPACE CASACORE - BEGIN

//-------------------------------------------------------------------------

MSFieldIndex::MSFieldIndex(const MSField& field) : msFieldCols_p(field) {
  // Construct from an MS FIELD subtable
  // Input:
  //    field           const MSField&           Input MSField object
  // Output to private data:
  //    msFieldCols_p   MSFieldColumns         MSField columns accessor
  //    fieldIds_p      Vector<Int>              Field id's
  //    nrows_p         Int                      Number of rows
  //
  // Generate an array of field id's, used in later queries
  nrows_p = msFieldCols_p.nrow();
  fieldIds_p.resize(nrows_p);
  indgen(fieldIds_p);
}

//-------------------------------------------------------------------------

Vector<int> MSFieldIndex::matchFieldRegexOrPattern(const std::string& pattern, const bool regex) {
  Vector<int> IDs;
  IDs = matchFieldNameRegexOrPattern(pattern, regex);
  if (IDs.nelements() == 0) IDs = matchFieldCodeRegexOrPattern(pattern, regex);
  return IDs;
}
//-------------------------------------------------------------------------

Vector<int> MSFieldIndex::matchFieldNameRegexOrPattern(const std::string& pattern,
                                                       const bool regex) {
  // Match a field name to a set of field id's
  // Input:
  //    name             const String&            Field name to match
  // Output:
  //    matchFieldName   Vector<Int>              Matching field id's
  //
  int pos = 0;
  Regex reg;
  //   String strippedPattern = stripWhite(pattern);
  const std::string& strippedPattern = pattern;
  try {
    if (regex)
      reg = strippedPattern;
    else
      reg = reg.fromPattern(strippedPattern);
  } catch (...)  // Since I (SB) don't know the type of exception Regex throws, catch them all!
  {
    std::ostringstream Mesg;
    Mesg << "Field Expression: Invalid regular expression \"" << pattern << "\"";
    throw(MSSelectionFieldParseError(Mesg.str().c_str()));
  }
  //    cerr << "Pattern = " << strippedPattern << "  Regex = " << reg.regexp() << std::endl;
  Vector<std::string> names = msFieldCols_p.name().getColumn();
  Vector<bool> flagRow = msFieldCols_p.flagRow().getColumn();
  IPosition sh(names.shape());
  LogicalArray maskArray(sh, false);
  IPosition i = sh;
  for (i(0) = 0; i(0) < sh(0); i(0)++) {
    std::string sname = stripWhite(names(i));  // Strip leading and trailing blanks
    int ret = RegexMatches(sname, reg, pos);
    maskArray(i) = ((ret > 0) && !flagRow(i));
  }

  MaskedArray<int> maskFieldID(fieldIds_p, maskArray);
  return maskFieldID.getCompressedArray();
}

Vector<int> MSFieldIndex::maskFieldIDs(const Vector<int>& ids) {
  Vector<int> tmp = set_intersection(fieldIds_p, ids);
  return tmp;
}
//-------------------------------------------------------------------------

Vector<int> MSFieldIndex::matchFieldCodeRegexOrPattern(const std::string& pattern,
                                                       const bool regex) {
  // Match a field name to a set of field id's
  // Input:
  //    name             const String&            Field name to match
  // Output:
  //    matchFieldName   Vector<Int>              Matching field id's
  //
  int pos = 0;
  Regex reg;
  if (regex)
    reg = pattern;
  else
    reg = reg.fromPattern(pattern);

  //    cerr << "Pattern = " << pattern << "  Regex = " << reg.regexp() << std::endl;
  Vector<bool> flagRow = msFieldCols_p.flagRow().getColumn();
  Vector<std::string> codes = msFieldCols_p.code().getColumn();
  IPosition sh(codes.shape());
  LogicalArray maskArray(sh, false);
  IPosition i = sh;
  for (i(0) = 0; i(0) < sh(0); i(0)++) {
    int ret = RegexMatches(codes(i), reg, pos);
    maskArray(i) = ((ret > 0) && !flagRow(i));
  }

  MaskedArray<int> maskFieldID(fieldIds_p, maskArray);
  return maskFieldID.getCompressedArray();
}

//-------------------------------------------------------------------------
Vector<int> MSFieldIndex::matchFieldNameOrCode(const std::string& name) {
  Vector<int> IDs;
  IDs = matchFieldName(name);
  if (IDs.nelements() == 0) IDs = matchFieldCode(name);
  return IDs;
}
//-------------------------------------------------------------------------

Vector<int> MSFieldIndex::matchFieldName(const std::string& name) {
  // Match a field name to a set of field id's
  // Input:
  //    name             const String&            Field name to match
  // Output:
  //    matchFieldName   Vector<Int>              Matching field id's
  //
  Vector<std::string> strippedNames = msFieldCols_p.name().getColumn();
  IPosition sh = strippedNames.shape();
  for (int i = 0; i < sh(0); i++) {
    std::string name = strippedNames(i);
    strippedNames(i) = stripWhite(name);
  }

  LogicalArray maskArray = (strippedNames == name && !msFieldCols_p.flagRow().getColumn());
  MaskedArray<int> maskFieldId(fieldIds_p, maskArray);

  return maskFieldId.getCompressedArray();
}

//-------------------------------------------------------------------------

Vector<int> MSFieldIndex::matchFieldCode(const std::string& code) {
  // Match a field code to a set of field id's
  // Input:
  //    code             const String&            Field code to match
  // Output:
  //    matchFieldCode   Vector<Int>              Matching field id's
  //
  Vector<std::string> strippedCodes = msFieldCols_p.code().getColumn();
  int n = strippedCodes.shape()(0);

  for (int i = 0; i < n; i++) {
    std::string name = strippedCodes(i);
    strippedCodes(i) = stripWhite(name);
  }

  LogicalArray maskArray = (strippedCodes == code && !msFieldCols_p.flagRow().getColumn());
  MaskedArray<int> maskFieldId(fieldIds_p, maskArray);
  return maskFieldId.getCompressedArray();
}

//-------------------------------------------------------------------------

Vector<int> MSFieldIndex::matchSubFieldName(const std::string& name) {
  // Match a field name to a set of field id's
  // Input:
  //    name             const String&            Field name to match
  // Output:
  //    matchFieldName   Vector<Int>              Matching field id's
  //

  Vector<std::string> fieldnames = msFieldCols_p.name().getColumn();
  unsigned int len = fieldnames.nelements();
  Vector<bool> matchfieldnames(len, false);
  for (unsigned int j = 0; j < len; j++) {
    if (stripWhite(fieldnames[j]).find(name) != std::string::npos) matchfieldnames(j) = true;
  }
  LogicalArray maskArray(matchfieldnames && !msFieldCols_p.flagRow().getColumn());
  MaskedArray<int> maskFieldId(fieldIds_p, maskArray);
  return maskFieldId.getCompressedArray();
}

//-------------------------------------------------------------------------

Vector<int> MSFieldIndex::matchFieldName(const Vector<std::string>& names) {
  // Match a set of field names to a set of field id's
  // Input:
  //    names            const Vector<std::string>&    Field names to match
  // Output:
  //    matchFieldNames  Vector<Int>              Matching field id's
  //
  Vector<int> matchedFieldIds;
  // Match each field name individually
  for (unsigned int fld = 0; fld < names.nelements(); fld++) {
    // Add to list of field id's
    Vector<int> currentMatch = matchFieldName(names(fld));
    if (currentMatch.nelements() > 0) {
      Vector<int> temp(matchedFieldIds);
      matchedFieldIds.resize(matchedFieldIds.nelements() + currentMatch.nelements(), true);
      matchedFieldIds = concatenateArray(temp, currentMatch);
    }
  }
  return matchedFieldIds;
}

//-------------------------------------------------------------------------

Vector<int> MSFieldIndex::matchSourceId(const int& sourceId) {
  // Match a source id to a set of field id's
  // Input:
  //    sourceId        const Int&               Source id to match
  // Output:
  //    matchSourceId   Vector<Int>              Matching field id's
  //
  LogicalArray maskArray =
      (msFieldCols_p.sourceId().getColumn() == sourceId && !msFieldCols_p.flagRow().getColumn());
  MaskedArray<int> maskFieldId(fieldIds_p, maskArray);
  return maskFieldId.getCompressedArray();
}

//-------------------------------------------------------------------------

Vector<int> MSFieldIndex::matchSourceId(const Vector<int>& sourceIds) {
  // Match a set of source id's to a set of field id's
  // Input:
  //    sourceIds       const Vector<Int>&       Source id's to match
  // Output:
  //    matchSourceIds  Vector<Int>              Matching field id's
  //
  Vector<int> matchedFieldIds;
  // Match each field name individually
  for (unsigned int fld = 0; fld < sourceIds.nelements(); fld++) {
    // Add to list of field id's
    Vector<int> currentMatch = matchSourceId(sourceIds(fld));
    if (currentMatch.nelements() > 0) {
      Vector<int> temp(matchedFieldIds);
      matchedFieldIds.resize(matchedFieldIds.nelements() + currentMatch.nelements(), true);
      matchedFieldIds = concatenateArray(temp, currentMatch);
    }
  }
  return matchedFieldIds;
}

//-------------------------------------------------------------------------
Vector<int> MSFieldIndex::matchFieldIDLT(const int n) {
  LogicalArray maskArray = (fieldIds_p < n && !msFieldCols_p.flagRow().getColumn());
  MaskedArray<int> maskFieldId(fieldIds_p, maskArray);
  return maskFieldId.getCompressedArray();
}

//-------------------------------------------------------------------------
Vector<int> MSFieldIndex::matchFieldIDGT(const int n) {
  LogicalArray maskArray = (fieldIds_p > n && !msFieldCols_p.flagRow().getColumn());
  MaskedArray<int> maskFieldId(fieldIds_p, maskArray);
  return maskFieldId.getCompressedArray();
}
//-------------------------------------------------------------------------

Vector<int> MSFieldIndex::matchFieldIDGTAndLT(const int n0, const int n1) {
  LogicalArray maskArray =
      (fieldIds_p > n0 && fieldIds_p < n1 && !msFieldCols_p.flagRow().getColumn());
  MaskedArray<int> maskFieldId(fieldIds_p, maskArray);
  return maskFieldId.getCompressedArray();
}
//-------------------------------------------------------------------------
// Input list modifier. Elements in the list greater than the number
// of fields are converted to string and matched against field
// names.  If a match is found, the element is replaced with the
// matched name ID (sub-table row number).  Elements less than the
// number of fields are left unmodified.
void MSFieldIndex::matchIdAgainstNames(Vector<int>& list) {
  for (unsigned int i = 0; i < list.nelements(); i++)
    if ((unsigned int)list[i] >= fieldIds_p.nelements()) {
      std::stringstream ss;
      ss << list[i];
      Vector<int> id = matchFieldName(ss.str());
      if (id.nelements() > 0) list[i] = id[0];
    }
}
//-------------------------------------------------------------------------
Vector<int> MSFieldIndex::validateIndices(const Vector<int>& ids) {
  //
  // If any of the IDs is out of range, produce a warning message (and
  // a tip for more reasonable behaviour), and attempt the
  // integar-as-name parsing (yuck) and produce a warning based on
  // the result.
  //
  Vector<int> modifiedIds(ids);  // Make a writeable copy
  vector<int> outOfRangeIdList, intAsNameIdList;
  for (unsigned int i = 0; i < ids.nelements(); i++)
    if ((ids[i] < 0) || (ids[i] > (int)fieldIds_p.nelements() - 1)) {
      std::ostringstream intAsName;
      outOfRangeIdList.push_back(ids[i]);
      //	  throw(MSSelectionFieldParseError(Mesg.str()));
      //	  logIO << Mesg.str() << LogIO::WARN << LogIO::POST;
      //
      // Integar-as-name parsing
      //
      intAsName << ids[i];
      Vector<int> intAsNameID = matchFieldNameOrCode(intAsName.str());
      if (intAsNameID.nelements() > 0) {
        modifiedIds[i] = intAsNameID[0];
        intAsNameIdList.push_back(ids[i]);
      }
    }
  LogIO logIO;
  if (outOfRangeIdList.size()) {
    std::ostringstream Mesg;
    Mesg << "Field Expression: Found out-of-range index(s) in the list (";
    for (unsigned int i = 0; i < outOfRangeIdList.size(); i++) Mesg << outOfRangeIdList[i] << " ";
    Mesg << ")" << " [TIP: Double-quoted strings forces name matching]";
    logIO << Mesg.str() << LogIO::WARN << LogIO::POST;
  }
  if (intAsNameIdList.size()) {
    std::ostringstream Mesg;
    Mesg << "Field Expression: Successfully parsed \"";
    for (unsigned int i = 0; i < intAsNameIdList.size(); i++) Mesg << intAsNameIdList[i] << " ";
    Mesg << "\" as name(s) and failed for the rest (please ensure this is what you intended).";
    logIO << Mesg.str() << LogIO::WARN << LogIO::POST;
  }
  //    throw(MSSelectionFieldWarning(Mesg.str()));
  return modifiedIds;
}

}  // namespace casacore
