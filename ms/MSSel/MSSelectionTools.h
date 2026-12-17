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

#ifndef MS_MSSELECTIONTOOLS_H
#define MS_MSSELECTIONTOOLS_H

// # Includes
#include <casacore/casa/aips.h>
#include <casacore/casa/Arrays/Vector.h>
#include <casacore/ms/MSSel/MSSelection.h>

#include <string>

namespace casacore {  // # NAMESPACE CASACORE - BEGIN

// Get the intersection or union of IDs (such as FieldId).
Vector<int> set_intersection(const Vector<int>& v1, const Vector<int>& v2);
Vector<int> set_union(const Vector<int>& v1, const Vector<int>& v2);

// Collective selection returning a selected MS.
bool mssSetData(const MeasurementSet& ms, MeasurementSet& selectedMS,
                const std::string& outMSName = "", const std::string& timeExpr = "",
                const std::string& antennaExpr = "", const std::string& fieldExpr = "",
                const std::string& spwExpr = "", const std::string& uvDistExpr = "",
                const std::string& taQLExpr = "", const std::string& polnExpr = "",
                const std::string& scanExpr = "", const std::string& arrayExpr = "",
                const std::string& stateExpr = "", const std::string& obsExpr = "",
                MSSelection* mss = NULL);

// Added feedExpr
bool mssSetData2(const MeasurementSet& ms, MeasurementSet& selectedMS,
                 const std::string& outMSName = "", const std::string& timeExpr = "",
                 const std::string& antennaExpr = "", const std::string& fieldExpr = "",
                 const std::string& spwExpr = "", const std::string& uvDistExpr = "",
                 const std::string& taQLExpr = "", const std::string& polnExpr = "",
                 const std::string& scanExpr = "", const std::string& arrayExpr = "",
                 const std::string& stateExpr = "", const std::string& obsExpr = "",
                 const std::string& feedExpr = "", MSSelection* mss = NULL);

// Collective selection also returning in-row (corr/chan) slices
bool mssSetData(const MeasurementSet& ms, MeasurementSet& selectedMS,
                Vector<Vector<Slice>>& chanSlices, Vector<Vector<Slice>>& corrSlices,
                const std::string& outMSName = "", const std::string& timeExpr = "",
                const std::string& antennaExpr = "", const std::string& fieldExpr = "",
                const std::string& spwExpr = "", const std::string& uvDistExpr = "",
                const std::string& taQLExpr = "", const std::string& polnExpr = "",
                const std::string& scanExpr = "", const std::string& arrayExpr = "",
                const std::string& stateExpr = "", const std::string& obsExpr = "",
                const int defaultChanStep = 1, MSSelection* mss = NULL);

// Added feedExpr
bool mssSetData2(const MeasurementSet& ms, MeasurementSet& selectedMS,
                 Vector<Vector<Slice>>& chanSlices, Vector<Vector<Slice>>& corrSlices,
                 const std::string& outMSName = "", const std::string& timeExpr = "",
                 const std::string& antennaExpr = "", const std::string& fieldExpr = "",
                 const std::string& spwExpr = "", const std::string& uvDistExpr = "",
                 const std::string& taQLExpr = "", const std::string& polnExpr = "",
                 const std::string& scanExpr = "", const std::string& arrayExpr = "",
                 const std::string& stateExpr = "", const std::string& obsExpr = "",
                 const std::string& feedExpr = "", const int defaultChanStep = 1,
                 MSSelection* mss = NULL);

bool getSelectedTable(Table& selectedTab, const Table& baseTab, TableExprNode& fullTEN,
                      const std::string& outName);

Record mssSelectedIndices(MSSelection& mss, const MeasurementSet* ms);

std::string stripWhite(const std::string& str, bool onlyends = true);
int tokenize(const std::string& str, const std::string& sep, Vector<std::string>& tokens,
             bool upCase = false);
Vector<std::string>& split(const std::string& s, char delim, Vector<std::string>& elems);
}  // namespace casacore

#endif
