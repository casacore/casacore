// # MSSelectionTools.h: Classes to hold results from antenna grammar parser
// # Copyright (C) 1994,1995,1997,1998,1999,2000,2001,2003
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
// # Includes
#include <casacore/casa/aips.h>
#include <casacore/casa/BasicSL/String.h>
#include <casacore/casa/Containers/Record.h>
#include <casacore/casa/Arrays/Vector.h>
#include <casacore/ms/MSSel/MSSelection.h>
#include <casacore/ms/MSSel/MSSelectionTools.h>
#include <string.h>
#include <iostream>
#include <string>
namespace casacore {  // # NAMESPACE CASACORE - BEGIN
//
//----------------------------------------------------------------------------
//
Vector<int> set_intersection(const Vector<int>& v1, const Vector<int>& v2) {
  Vector<int> loc;
  bool found = false;
  int n1 = v1.nelements(), n2 = v2.nelements();

  for (int i = 0; i < n1; i++) {
    found = false;
    for (int j = 0; j < n2; j++)
      if (v2(j) == v1(i)) {
        found = true;
        break;
      }
    if (found) {
      loc.resize(loc.nelements() + 1, true);
      loc(loc.nelements() - 1) = v1(i);
    }
  }

  return loc;
}
//
//----------------------------------------------------------------------------
//
Vector<int> set_union(const Vector<int>& v1, const Vector<int>& v2) {
  Vector<int> loc;
  bool found = false;
  loc = v2;
  int n1 = v1.nelements(), n2;

  for (int i = 0; i < n1; i++) {
    n2 = loc.nelements();
    found = false;
    for (int j = 0; j < n2; j++)
      if (loc(j) == v1(i)) {
        found = true;
        break;
      }
    if (!found) {
      loc.resize(loc.nelements() + 1, true);
      loc(loc.nelements() - 1) = v1(i);
    }
  }

  return loc;
}
//
//----------------------------------------------------------------------------
//
bool mssSetData(const MeasurementSet& ms, MeasurementSet& selectedMS, const std::string& outMSName,
                const std::string& timeExpr, const std::string& antennaExpr,
                const std::string& fieldExpr, const std::string& spwExpr,
                const std::string& uvDistExpr, const std::string& taQLExpr,
                const std::string& polnExpr, const std::string& scanExpr,
                const std::string& arrayExpr, const std::string& stateExpr,
                const std::string& obsExpr, MSSelection* mymss) {
  return mssSetData2(ms, selectedMS, outMSName, timeExpr, antennaExpr, fieldExpr, spwExpr,
                     uvDistExpr, taQLExpr, polnExpr, scanExpr, arrayExpr, stateExpr, obsExpr, "",
                     mymss);
}

bool mssSetData2(const MeasurementSet& ms, MeasurementSet& selectedMS, const std::string& outMSName,
                 const std::string& timeExpr, const std::string& antennaExpr,
                 const std::string& fieldExpr, const std::string& spwExpr,
                 const std::string& uvDistExpr, const std::string& taQLExpr,
                 const std::string& polnExpr, const std::string& scanExpr,
                 const std::string& arrayExpr, const std::string& stateExpr,
                 const std::string& obsExpr, const std::string& feedExpr, MSSelection* mymss) {
  //
  // Parse the various expressions and produce the accmuluated TEN
  // internally.
  //

  MSSelection* mss = mymss;
  bool rstat;
  if (mss == NULL) mss = new MSSelection();

  try {
    mss->reset2(ms, MSSelection::PARSE_NOW, timeExpr, antennaExpr, fieldExpr, spwExpr, uvDistExpr,
                taQLExpr, polnExpr, scanExpr, arrayExpr, stateExpr, obsExpr, feedExpr);
    //
    // Apply the internal accumulated TEN to the MS and produce the
    // selected MS.
    //
    // If the accumulated TEN is NULL, this returns false.  Else
    // return true.
    //
    rstat = mss->getSelectedMS(selectedMS, outMSName);
  } catch (std::exception& x) {
    if (mymss == NULL) delete mss;
    throw;
  }

  if (mymss == NULL) delete mss;
  return rstat;
}

//
//----------------------------------------------------------------------------
//
bool mssSetData(const MeasurementSet& ms, MeasurementSet& selectedMS,
                Vector<Vector<Slice>>& chanSlices, Vector<Vector<Slice>>& corrSlices,
                const std::string& outMSName, const std::string& timeExpr,
                const std::string& antennaExpr, const std::string& fieldExpr,
                const std::string& spwExpr, const std::string& uvDistExpr,
                const std::string& taQLExpr, const std::string& polnExpr,
                const std::string& scanExpr, const std::string& arrayExpr,
                const std::string& stateExpr, const std::string& obsExpr, const int defaultChanStep,
                MSSelection* mymss) {
  return mssSetData2(ms, selectedMS, chanSlices, corrSlices, outMSName, timeExpr, antennaExpr,
                     fieldExpr, spwExpr, uvDistExpr, taQLExpr, polnExpr, scanExpr, arrayExpr,
                     stateExpr, obsExpr, "", defaultChanStep, mymss);
}

bool mssSetData2(const MeasurementSet& ms, MeasurementSet& selectedMS,
                 Vector<Vector<Slice>>& chanSlices, Vector<Vector<Slice>>& corrSlices,
                 const std::string& outMSName, const std::string& timeExpr,
                 const std::string& antennaExpr, const std::string& fieldExpr,
                 const std::string& spwExpr, const std::string& uvDistExpr,
                 const std::string& taQLExpr, const std::string& polnExpr,
                 const std::string& scanExpr, const std::string& arrayExpr,
                 const std::string& stateExpr, const std::string& obsExpr,
                 const std::string& feedExpr, const int defaultChanStep, MSSelection* mymss) {
  //
  // Parse the various expressions and produce the accmuluated TEN
  // internally.
  //
  MSSelection* mss = mymss;
  bool rstat;
  if (mss == NULL) mss = new MSSelection();

  try {
    mss->reset2(ms, MSSelection::PARSE_NOW, timeExpr, antennaExpr, fieldExpr, spwExpr, uvDistExpr,
                taQLExpr, polnExpr, scanExpr, arrayExpr, stateExpr, obsExpr, feedExpr);
    //
    // Apply the internal accumulated TEN to the MS and produce the
    // selected MS.
    //
    // If the accumulated TEN is NULL, this returns false.  Else
    // return true.
    //
    rstat = mss->getSelectedMS(selectedMS, outMSName);

    // Get in-row selection info
    mss->getChanSlices(chanSlices, &ms, defaultChanStep);
    mss->getCorrSlices(corrSlices, &ms);
  } catch (std::exception& x) {
    if (mymss == NULL) delete mss;
    throw;
  }
  if (mymss == NULL) delete mss;
  return rstat;
}

//
//----------------------------------------------------------------------------
//
std::string stripWhite(const std::string& str, bool onlyends) {
  // if ((str == "" ) || (str.length() <=0)) return str;
  int j0, j1;
  j0 = 0;
  j1 = str.length() - 1;
  if (onlyends) {
    while ((j0 <= j1) && (str[j0] == ' ')) j0++;
    while ((j1 >= j0) && (str[j1] == ' ')) j1--;
  }
  return str.substr(j0, j1 - j0 + 1);
}
//
//----------------------------------------------------------------------------
//
Record mssSelectedIndices(MSSelection& thisSelection, const MeasurementSet* ms) {
  Record retval;
  TableExprNode exprNode = thisSelection.toTableExprNode(ms);
  Vector<int> fieldlist = thisSelection.getFieldList();
  Vector<int> spwlist = thisSelection.getSpwList();
  Vector<int> scanlist = thisSelection.getScanList();
  Vector<int> antenna1list = thisSelection.getAntenna1List();
  Vector<int> antenna2list = thisSelection.getAntenna2List();
  Matrix<int> chanlist = thisSelection.getChanList();
  Matrix<int> baselinelist = thisSelection.getBaselineList();
  Vector<int> ddIDList = thisSelection.getDDIDList();
  Vector<int> spwDDIDList = thisSelection.getSPWDDIDList();
  Vector<int> stateIDList = thisSelection.getStateObsModeList();
  Vector<int> observationIDList = thisSelection.getObservationList();
  Vector<int> feed1List = thisSelection.getFeed1List();
  Vector<int> feed2List = thisSelection.getFeed2List();
  Vector<int> feedPairList = thisSelection.getFeedPairList();
  std::map<int, Vector<int>> polMap = thisSelection.getPolMap();
  std::map<int, Vector<Vector<int>>> corrMap = thisSelection.getCorrMap();
  Vector<int> allDDIDList;
  if (ddIDList.nelements() == 0)
    allDDIDList = spwDDIDList;
  else if (spwDDIDList.nelements() == 0)
    allDDIDList = ddIDList;
  else
    allDDIDList = set_intersection(ddIDList, spwDDIDList);

  retval.define("spw", spwlist);
  retval.define("field", fieldlist);
  retval.define("scan", scanlist);
  retval.define("antenna1", antenna1list);
  retval.define("antenna2", antenna2list);
  retval.define("baselines", baselinelist);
  retval.define("channel", chanlist);
  retval.define("poldd", ddIDList);
  retval.define("spwdd", spwDDIDList);
  retval.define("dd", allDDIDList);
  retval.define("stateid", stateIDList);
  retval.define("observationid", observationIDList);
  retval.define("feed1", feed1List);
  retval.define("feed2", feed2List);
  retval.define("feedpairs", feedPairList);

  return retval;
}
//
//----------------------------------------------------------------------------
//
int tokenize(const std::string& str, const std::string& sep, Vector<std::string>& tokens,
             bool upcase) {
  std::string tmpStr(str);
  /* String::size_type tokpos,startpos=0; */
  if (upcase) ToUpperCaseInPlace(tmpStr);
  char* sep_p = (char*)sep.c_str();

  char* tok = strtok((char*)tmpStr.c_str(), sep_p);
  if (tok) {
    tokens.resize(1);
    tokens(0) = tok;
    while ((tok = strtok((char*)NULL, sep_p))) {
      tokens.resize(tokens.nelements() + 1, true);
      tokens(tokens.nelements() - 1) = stripWhite(std::string(tok), true).c_str();
    }
  } else {
    tokens.resize(1);
    tokens(0) = tmpStr;
  }
  return tokens.nelements();
  /*
  while ((tokpos=tmpStr.index(sep,startpos)))
    {
      tokens.resize(tokens.nelements()+1,True);
      if (tokpos==String::npos)
        tokens(tokens.nelements()-1)=tmpStr.after(startpos-1);
      else
        tokens(tokens.nelements()-1)=tmpStr.before(sep,startpos);

      if (tokpos==String::npos) break;

      startpos=tokpos+1;
    }

  return (int)(tokens.nelements());
  */
}
//
//----------------------------------------------------------------------------
// Split a give string at delimiter delim and return the restul elems.
//
Vector<std::string>& split(const std::string& s, char delim, Vector<std::string>& elems) {
  std::stringstream ss(s);
  std::string item;
  std::vector<std::string> tmp;
  while (std::getline(ss, item, delim)) tmp.push_back(item);

  elems.resize(tmp.size());
  for (unsigned int i = 0; i < tmp.size(); i++) elems[i] = tmp[i];
  return elems;
}

bool getSelectedTable(Table& selectedTab, const Table& baseTab, TableExprNode& fullTEN,
                      const std::string& outName) {
  bool newRefTab = false;
  if ((!fullTEN.isNull()) && (fullTEN.nrow() > 0)) {
    selectedTab = Table((baseTab)(fullTEN));
    // If the TEN was not NULL and at least one expression was
    // non-blank, and still resulted in a zero selected rows.
    if (selectedTab.nrow() == 0)
      throw(
          MSSelectionNullSelection("MSSelectionNullSelection : The selected table has zero rows."));
    if (outName != "") selectedTab.rename(outName, Table::New);
    selectedTab.flush();
    newRefTab = true;
  }

  return newRefTab;
}

}  // namespace casacore
