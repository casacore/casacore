// # MSAntennaParse.h: Classes to hold results from antenna grammar parser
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

#ifndef MS_MSANTENNAPARSE_H
#define MS_MSANTENNAPARSE_H

// # Includes
#include <casacore/casa/aips.h>
#include <casacore/ms/MSSel/MSParse.h>
#include <casacore/ms/MSSel/MSSelectionErrorHandler.h>
#include <casacore/casa/Arrays/Matrix.h>
#include <bitset>
#include <string>
namespace casacore {  // # NAMESPACE CASACORE - BEGIN

// # Forward Declarations

// <summary>
// Class to hold values from antenna grammar parser
// </summary>

// <use visibility=local>

// <reviewed reviewer="" date="" tests="">
// </reviewed>

// <prerequisite>
// # Classes you should understand before using this one.
// </prerequisite>

// <etymology>
// MSAntennaParse is the class used to parse a antenna command.
// </etymology>

// <synopsis>
// MSAntennaParse is used by the parser of antenna sub-expression statements.
// The parser is written in Bison and Flex in files MSAntennaGram.y and .l.
// The statements in there use the routines in this file to act
// upon a reduced rule.
// Since multiple tables can be given (with a shorthand), the table
// names are stored in a list. The variable names can be qualified
// by the table name and will be looked up in the appropriate table.
//
// The class MSAntennaParse only contains information about a table
// used in the table command. Global variables (like a list and a vector)
// are used in MSAntennaParse.cc to hold further information.
//
// Global functions are used to operate on the information.
// The main function is the global function msAntennaCommand.
// It executes the given STaQL command and returns the resulting ms.
// This is, in fact, the only function to be used by a user.
// </synopsis>

// <motivation>
// It is necessary to be able to give a ms command in ASCII.
// This can be used in a CLI or in the table browser to get a subset
// of a table or to sort a table.
// </motivation>

// # <todo asof="$DATE:$">
// # A List of bugs, limitations, extensions or planned refinements.
// # </todo>

class MSAntennaParse : public MSParse {
 public:
  // Define the operator types (&&&, &&, and &).
  enum BaselineListType { AutoCorrOnly = 0, AutoCorrAlso, CrossOnly };
  enum ComplexityLevels {
    RESET = 0,
    ANTREGEX,
    ANTLIST,
    STATIONREGEX,
    STATIONLIST,
    ANTATSTATIONLIST,
    BASELINELIST,
    HIGHESTLEVEL
  };

  // Default constructor
  MSAntennaParse();

  // Associate the ms.
  MSAntennaParse(const MeasurementSet* ms);

  MSAntennaParse(const MSAntenna& antSubTable, const TableExprNode& ant1AsTEN,
                 const TableExprNode& ant2AsTEN);

  ~MSAntennaParse() {
    column1AsTEN_p = TableExprNode();
    column2AsTEN_p = TableExprNode();
  }

  // Add the given antennae selection.
  const TableExprNode* selectAntennaIds(const Vector<int>& antennaIds,
                                        BaselineListType baselineType = CrossOnly,
                                        bool negate = false);

  // Add the given baseline selection.
  const TableExprNode* selectAntennaIds(const Vector<int>& antennaIds1,
                                        const Vector<int>& antennaIds2,
                                        BaselineListType baselineType = CrossOnly,
                                        bool negate = false);

  // Select by name or station number.
  const TableExprNode* selectNameOrStation(const Vector<std::string>& antenna,
                                           BaselineListType baselineType = CrossOnly,
                                           bool negate = false);
  const TableExprNode* selectNameOrStation(const Vector<std::string>& antenna1,
                                           const Vector<std::string>& antenna2,
                                           BaselineListType baselineType = CrossOnly,
                                           bool negate = false);

  const TableExprNode* selectNameOrStation(const std::string& antenna1, const std::string& antenna2,
                                           BaselineListType baselineType = CrossOnly,
                                           bool negate = false);

  // Selection on baseline regex
  const TableExprNode* selectBLRegex(const std::vector<std::string>& lengths, bool negate = false);

  // Selection on baseline length
  const TableExprNode* selectLength(const std::vector<double>& lengths, bool negate = false);

  // Get a pointer to the table expression node object.
  TableExprNode node() const { return node_p; }
  const Vector<int>& selectedAnt1() const { return ant1List; }
  const Vector<int>& selectedAnt2() const { return ant2List; }
  const Matrix<int>& selectedBaselines() const { return baselineList; }

  // Get the factor to convert the given unit to m.
  static double getUnitFactor(const char* unit);

  void setComplexity(const ComplexityLevels& level = RESET) {
    if (level == RESET)
      complexity.reset();
    else
      complexity.set(level, true);
  }
  std::bitset<HIGHESTLEVEL> getComplexity() { return complexity; }
  MSAntenna& subTable() { return msSubTable_p; }

 private:
  const TableExprNode* makeBLNode(const Matrix<bool>& match, bool negate);
  const TableExprNode* setTEN(TableExprNode& condition, BaselineListType baselineType = CrossOnly,
                              bool negate = false);
  Matrix<double> getBaselineLengths();
  void makeBaselineList(const Vector<int>& a1, const Vector<int>& a2, Matrix<int>& b,
                        BaselineListType baselineType = CrossOnly, bool negate = false);
  void makeAntennaList(Vector<int>& antList, const Vector<int>& thisList, bool negate = false);
  bool addBaseline(const Matrix<int>& baselist, const int ant1, const int ant2,
                   BaselineListType baselineType = CrossOnly);

  // # Data members.
 public:
  static MSAntennaParse* thisMSAParser;
  static std::shared_ptr<MSSelectionErrorHandler> thisMSAErrorHandler;
  static void cleanupErrorHandler() { thisMSAErrorHandler.reset(); }
  std::bitset<HIGHESTLEVEL> complexity;

 private:
  TableExprNode node_p;
  const std::string colName1, colName2;
  Vector<int> ant1List, ant2List;
  Matrix<int> baselineList;
  MSAntenna msSubTable_p;
  static TableExprNode column1AsTEN_p, column2AsTEN_p;
};

}  // namespace casacore

#endif
