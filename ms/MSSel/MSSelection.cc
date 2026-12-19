// # MSSelection.cc: Implementation of MSSelection.h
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
//----------------------------------------------------------------------------

#include <casacore/ms/MSSel/MSSelection.h>
#include <casacore/ms/MSSel/MSAntennaGram.h>
#include <casacore/ms/MSSel/MSCorrGram.h>
#include <casacore/ms/MSSel/MSFieldGram.h>
#include <casacore/ms/MSSel/MSSpwGram.h>
#include <casacore/ms/MSSel/MSScanGram.h>
#include <casacore/ms/MSSel/MSArrayGram.h>
#include <casacore/ms/MSSel/MSTimeGram.h>
#include <casacore/ms/MSSel/MSUvDistGram.h>
#include <casacore/ms/MSSel/MSPolnGram.h>
#include <casacore/ms/MSSel/MSStateGram.h>
#include <casacore/ms/MSSel/MSObservationGram.h>
#include <casacore/ms/MSSel/MSFeedGram.h>
#include <casacore/ms/MeasurementSets/MSRange.h>
#include <casacore/tables/TaQL/TableParse.h>
#include <casacore/tables/TaQL/RecordGram.h>

#include <casacore/ms/MeasurementSets/MSMainColumns.h>
#include <casacore/measures/Measures/MeasureHolder.h>
#include <casacore/measures/Measures/MEpoch.h>
#include <casacore/casa/Quanta/MVTime.h>
#include <casacore/casa/Quanta/QuantumHolder.h>
#include <casacore/casa/Arrays/ArrayMath.h>
#include <casacore/casa/Containers/Record.h>
#include <casacore/casa/Utilities/DataType.h>
#include <casacore/casa/iostream.h>
#include <casacore/ms/MSSel/MSSelectionError.h>
#include <casacore/ms/MSSel/MSSSpwErrorHandler.h>
#include <casacore/ms/MSSel/MSSelectionTools.h>
#include <casacore/ms/MSSel/MSSelectableTable.h>
#include <casacore/ms/MSSel/MSSelectableMainColumn.h>
#include <casacore/ms/MSSel/MSAntennaParse.h>
#include <casacore/ms/MSSel/MSStateParse.h>
#include <casacore/ms/MSSel/MSSpwParse.h>
#include <casacore/casa/Logging/LogIO.h>
#include <casacore/casa/Exceptions/Error.h>
#include <casacore/casa/Utilities/GenSort.h>
#include <casacore/ms/MeasurementSets/MSColumns.h>

#include <string>

namespace casacore {  // # NAMESPACE CASACORE - BEGIN

//----------------------------------------------------------------------------

MSSelection::MSSelection()
    : fullTEN_p(),
      ms_p(NULL),
      antennaExpr_p(""),
      fieldExpr_p(""),
      spwExpr_p(""),
      scanExpr_p(""),
      arrayExpr_p(""),
      timeExpr_p(""),
      uvDistExpr_p(""),
      polnExpr_p(""),
      taqlExpr_p(""),
      stateExpr_p(""),
      observationExpr_p(""),
      feedExpr_p(""),
      exprOrder_p(MAX_EXPR, int(NO_EXPR)),
      antenna1IDs_p(),
      antenna2IDs_p(),
      fieldIDs_p(),
      spwIDs_p(),
      scanIDs_p(),
      arrayIDs_p(),
      ddIDs_p(),
      observationIDs_p(),
      feed1IDs_p(),
      feed2IDs_p(),
      baselineIDs_p(),
      feedPairIDs_p(),
      selectedTimesList_p(),
      selectedUVRange_p(),
      selectedUVUnits_p(),
      maxScans_p(1000),
      maxObs_p(1000),
      maxArray_p(1000),
      isMS_p(true),
      toTENCalled_p(false) {
  clear();               // Clear the internals of the MSSelection object
  clearErrorHandlers();  // Clear the static error handlers
  // Install the default error handlers
  initErrorHandler(ANTENNA_EXPR);
  initErrorHandler(STATE_EXPR);
  initErrorHandler(SPW_EXPR);
  initErrorHandler(FEED_EXPR);
}

//----------------------------------------------------------------------------

MSSelection::MSSelection(const MeasurementSet& ms, const MSSMode& mode, const std::string& timeExpr,
                         const std::string& antennaExpr, const std::string& fieldExpr,
                         const std::string& spwExpr, const std::string& uvDistExpr,
                         const std::string& taqlExpr, const std::string& polnExpr,
                         const std::string& scanExpr, const std::string& arrayExpr,
                         const std::string& stateExpr, const std::string& observationExpr,
                         const std::string& feedExpr)
    : fullTEN_p(),
      ms_p(&ms),
      antennaExpr_p(""),
      fieldExpr_p(""),
      spwExpr_p(""),
      scanExpr_p(""),
      arrayExpr_p(""),
      timeExpr_p(""),
      uvDistExpr_p(""),
      polnExpr_p(""),
      taqlExpr_p(""),
      stateExpr_p(""),
      observationExpr_p(""),
      feedExpr_p(""),
      exprOrder_p(MAX_EXPR, int(NO_EXPR)),
      antenna1IDs_p(),
      antenna2IDs_p(),
      fieldIDs_p(),
      spwIDs_p(),
      scanIDs_p(),
      ddIDs_p(),
      baselineIDs_p(),
      feedPairIDs_p(),
      selectedTimesList_p(),
      selectedUVRange_p(),
      selectedUVUnits_p(),
      maxScans_p(1000),
      maxObs_p(1000),
      maxArray_p(1000),
      isMS_p(true),
      toTENCalled_p(false) {
  //
  // Do not initialize the private string variables directly. Instead
  // using the setExpr* methods to do that keeps that state of the
  // object consistent.
  //
  clear();               // Clear the internals of the MSSelection object
  clearErrorHandlers();  // Clear the static error handlers
  // Install the default error handlers
  initErrorHandler(ANTENNA_EXPR);
  initErrorHandler(STATE_EXPR);
  initErrorHandler(SPW_EXPR);
  initErrorHandler(FEED_EXPR);
  reset2(ms, mode, timeExpr, antennaExpr, fieldExpr, spwExpr, uvDistExpr, taqlExpr, polnExpr,
         scanExpr, arrayExpr, stateExpr, observationExpr, feedExpr);
}

//----------------------------------------------------------------------------

void MSSelection::reset(MSSelectableTable& msLike, const MSSMode& mode, const std::string& timeExpr,
                        const std::string& antennaExpr, const std::string& fieldExpr,
                        const std::string& spwExpr, const std::string& uvDistExpr,
                        const std::string& taqlExpr, const std::string& polnExpr,
                        const std::string& scanExpr, const std::string& arrayExpr,
                        const std::string& stateExpr, const std::string& observationExpr) {
  reset2(msLike, mode, timeExpr, antennaExpr, fieldExpr, spwExpr, uvDistExpr, taqlExpr, polnExpr,
         scanExpr, arrayExpr, stateExpr, observationExpr, "");
}

void MSSelection::reset2(MSSelectableTable& msLike, const MSSMode& mode,
                         const std::string& timeExpr, const std::string& antennaExpr,
                         const std::string& fieldExpr, const std::string& spwExpr,
                         const std::string& uvDistExpr, const std::string& taqlExpr,
                         const std::string& polnExpr, const std::string& scanExpr,
                         const std::string& arrayExpr, const std::string& stateExpr,
                         const std::string& observationExpr, const std::string& feedExpr) {
  ms_p = msLike.asMS();
  isMS_p = msLike.isMS();
  toTENCalled_p = false;
  //
  // Do not initialize the private string variables
  // directly. Instead using the setExpr* methods to do that so that
  // it keeps that state of the object consistent.
  //
  clear();  // Clear everything
  setAntennaExpr(antennaExpr);
  setFieldExpr(fieldExpr);
  setSpwExpr(spwExpr);
  setScanExpr(scanExpr);
  setArrayExpr(arrayExpr);
  setTimeExpr(timeExpr);
  setUvDistExpr(uvDistExpr);
  setPolnExpr(polnExpr);
  setTaQLExpr(taqlExpr);
  setStateExpr(stateExpr);
  setObservationExpr(observationExpr);
  setFeedExpr(feedExpr);
  // clearErrorHandlers();

  if (mode == PARSE_NOW) fullTEN_p = toTableExprNode(&msLike);
}

void MSSelection::reset(const MeasurementSet& ms, const MSSMode& mode, const std::string& timeExpr,
                        const std::string& antennaExpr, const std::string& fieldExpr,
                        const std::string& spwExpr, const std::string& uvDistExpr,
                        const std::string& taqlExpr, const std::string& polnExpr,
                        const std::string& scanExpr, const std::string& arrayExpr,
                        const std::string& stateExpr, const std::string& observationExpr) {
  reset2(ms, mode, timeExpr, antennaExpr, fieldExpr, spwExpr, uvDistExpr, taqlExpr, polnExpr,
         scanExpr, arrayExpr, stateExpr, observationExpr, "");
}

void MSSelection::reset2(const MeasurementSet& ms, const MSSMode& mode, const std::string& timeExpr,
                         const std::string& antennaExpr, const std::string& fieldExpr,
                         const std::string& spwExpr, const std::string& uvDistExpr,
                         const std::string& taqlExpr, const std::string& polnExpr,
                         const std::string& scanExpr, const std::string& arrayExpr,
                         const std::string& stateExpr, const std::string& observationExpr,
                         const std::string& feedExpr) {
  //
  // Do not initialize the private string variables directly. Instead
  // using the setExpr* methods to do that keeps that state of the
  // object consistent.
  //
  ms_p = &ms;

  clear();  // Clear the internals of the MSSelection object
  setAntennaExpr(antennaExpr);
  setFieldExpr(fieldExpr);
  setSpwExpr(spwExpr);
  setScanExpr(scanExpr);
  setArrayExpr(arrayExpr);
  setTimeExpr(timeExpr);
  setUvDistExpr(uvDistExpr);
  setPolnExpr(polnExpr);
  setTaQLExpr(taqlExpr);
  setStateExpr(stateExpr);
  setObservationExpr(observationExpr);
  setFeedExpr(feedExpr);

  if (mode == PARSE_NOW) fullTEN_p = toTableExprNode(ms_p);
}

//----------------------------------------------------------------------------

MSSelection::~MSSelection() {
  // If we created the error handler, we also take it out
  deleteErrorHandlers();
  deleteNodes();
}

//----------------------------------------------------------------------------

MSSelection::MSSelection(const Record& selectionItem)
    : antennaExpr_p(""),
      fieldExpr_p(""),
      spwExpr_p(""),
      scanExpr_p(""),
      arrayExpr_p(""),
      timeExpr_p(""),
      uvDistExpr_p(""),
      polnExpr_p(""),
      taqlExpr_p(""),
      stateExpr_p(""),
      observationExpr_p(""),
      feedExpr_p(""),
      antenna1IDs_p(),
      antenna2IDs_p(),
      fieldIDs_p(),
      spwIDs_p(),
      ddIDs_p(),
      feed1IDs_p(),
      feed2IDs_p(),
      baselineIDs_p(),
      feedPairIDs_p()

{
  // Construct from a record representing a selection item
  // Output to private data:
  //    antennaExpr_p             std::string Antenna STaQL expression
  //    polnExpr_p                std::string Polarization STaQL expression
  //    fieldExpr_p               std::string Field STaQL expression
  //    spwExpr_p                 std::string SPW STaQL expression
  //    scanExpr_p                std::string Scan STaQL expression
  //    arrayExpr_p               std::string Array_ID STaQL expression
  //    timeExpr_p                std::string Time STaQL expression
  //    uvDistExpr_p              std::string UV Distribution STaQL expression
  //    observation_p             std::string Observation ID STaQL expression
  //    taqlExpr_p                std::string TaQL expression
  //
  // Extract fields from the selection item record
  fromSelectionItem(selectionItem);
}

//----------------------------------------------------------------------------

MSSelection::MSSelection(const MSSelection& other) {
  // Copy constructor
  // Input:
  //    other            const MSSelection&    Existing MSSelection object
  // Output to private data:
  //
  if (this != &other) {
    this->antennaExpr_p = other.antennaExpr_p;
    this->fieldExpr_p = other.fieldExpr_p;
    this->spwExpr_p = other.spwExpr_p;
    this->scanExpr_p = other.scanExpr_p;
    this->observationExpr_p = other.observationExpr_p;
    this->arrayExpr_p = other.arrayExpr_p;
    this->timeExpr_p = other.timeExpr_p;
    this->uvDistExpr_p = other.uvDistExpr_p;
    this->taqlExpr_p = other.taqlExpr_p;
    this->polnExpr_p = other.polnExpr_p;
    this->stateExpr_p = other.stateExpr_p;
    this->feedExpr_p = other.feedExpr_p;
    this->exprOrder_p = other.exprOrder_p;
  }
}

//----------------------------------------------------------------------------

MSSelection& MSSelection::operator=(const MSSelection& other) {
  // Assignment operator
  // Input:
  //    other            const MSSelection&    RHS MSSelection object
  // Output to private data:
  //
  if (this != &other) {
    this->antennaExpr_p = other.antennaExpr_p;
    this->fieldExpr_p = other.fieldExpr_p;
    this->spwExpr_p = other.spwExpr_p;
    this->scanExpr_p = other.scanExpr_p;
    this->observationExpr_p = other.observationExpr_p;
    this->arrayExpr_p = other.arrayExpr_p;
    this->timeExpr_p = other.timeExpr_p;
    this->uvDistExpr_p = other.uvDistExpr_p;
    this->taqlExpr_p = other.taqlExpr_p;
    this->polnExpr_p = other.polnExpr_p;
    this->stateExpr_p = other.stateExpr_p;
    this->feedExpr_p = other.feedExpr_p;
    this->exprOrder_p = other.exprOrder_p;
    this->isMS_p = other.isMS_p;
  }

  return *this;
}

//----------------------------------------------------------------------------

TableExprNode MSSelection::getTEN(const MeasurementSet* ms) {
  // if (ms!=NULL) {resetTEN();toTableExprNode(ms);}
  // else if (ms_p==NULL) throw(MSSelectionError("MSSelection::getTEN() called without setting the
  // MS")); else toTableExprNode(ms_p);

  if (isMS_p == false) {
    if (toTENCalled_p == true)
      return fullTEN_p;
    else
      throw(MSSelectionError(
          "MSSelection::getTEN() called before calling MSSelection::toTableExprNode()"));
  }

  if (ms == NULL)
    if (ms_p == NULL)
      throw(MSSelectionError("MSSelection::getTEN() called without setting the MS"));
    else
      toTableExprNode(ms_p);
  else {
    resetTEN();
    toTableExprNode(ms);
  }

  return fullTEN_p;
}

//----------------------------------------------------------------------------

std::string MSSelection::indexExprStr(Vector<int> index) {
  std::string expression;

  for (unsigned int i = 0; i < index.nelements(); i++) {
    if (i == 0)
      expression = std::to_string(index[i]);
    else
      expression = expression + "," + std::to_string(index[i]);
  }

  return expression;
}

//----------------------------------------------------------------------------

std::string MSSelection::nameExprStr(Vector<std::string> name) {
  std::string expression;

  // SDJ Removed the placement of quotes around field names.  This seems
  // to be invalid now (Nov. 2006).
  // expression = "'";

  for (unsigned int i = 0; i < name.nelements(); i++) {
    if (i == 0)
      expression = expression + name[i];
    else
      expression = expression + ", " + name[i];
  }

  // expression = expression + "'";

  return expression;
}

//----------------------------------------------------------------------------

void MSSelection::deleteErrorHandlers() {
  MSAntennaParse::cleanupErrorHandler();
  MSStateParse::cleanupErrorHandler();
  MSSpwParse::cleanupErrorHandler();
  MSFeedParse::cleanupErrorHandler();
}

void MSSelection::deleteNodes() {
  //    msArrayGramParseDeleteNode();
  msCorrGramParseDeleteNode();
  msFieldGramParseDeleteNode();
  //    msScanGramParseDeleteNode();
  msSpwGramParseDeleteNode();
  msTimeGramParseDeleteNode();
  msUvDistGramParseDeleteNode();
  msStateGramParseDeleteNode();
}

//----------------------------------------------------------------------------
const MeasurementSet* MSSelection::getMS(MSSelectableTable* msLike) {
  const MeasurementSet* ms = msLike->asMS();
  isMS_p = msLike->isMS();

  //
  // When msLike is CTInterface, msLike->asMS() will return NULL.
  // In this case, *ms should also not be used anyway.
  //
  // When msLike is MSInterface, msLike->asMS() must return a usable
  // *ms.
  //
  if (msLike->isMS() && (ms == NULL))
    throw(
        MSSelectionError(std::string("MSSelection::toTableExprNode(MSSelectableTable*): "
                                     "MS pointer from MS-Like object is null")));

  if (!msLike->isMS() &&
      (
          // (fieldExpr_p != "")     ||
          // (antennaExpr_p != "")     ||
          // (timeExpr_p != "") ||         // Will be opened-up for CalTables in the future
          // (spwExpr_p != "")  ||         // Will be opened-up for CalTables in the future
          //(scanExpr_p != "")  ||
          //(observationExpr_p != "") ||
          (arrayExpr_p != "") || (uvDistExpr_p != "") ||
          //(taqlExpr_p != "") ||
          (polnExpr_p != "") || (stateExpr_p != "") || (feedExpr_p != "")))
    throw(MSSelectionError(std::string(
        "MSSelection::toTableExprNode(MSSelectableTable*): "
        "Only field-, spw-, scan-, time- and antenna-selection is supported for CalTables")));
  return ms;
}
//
//----------------------------------------------------------------------------
// Method to install the defaul error handler or reset existing
// error handlers. If the pointer to error handler is NULL, this
// method will install the default error handler.  If the pointer is
// != NULL, this method will reset the existing error handler.
//
// The operations in this method requires modifying the error
// handler pointer in various parsers (which are in C, not C++).
// This dual-purpose design of this method (reset or install error
// handlers) is to keep the handling of error-handler pointers
// localized to this method only.
//
void MSSelection::initErrorHandler(const MSExprType type) {
  switch (type) {
    case ANTENNA_EXPR: {
      if (!MSAntennaParse::thisMSAErrorHandler) {
        MSSelectionErrorHandler tt;
        setErrorHandler(ANTENNA_EXPR, &tt, true);
      } else
        MSAntennaParse::thisMSAErrorHandler->reset();
      break;
    }
    case FEED_EXPR: {
      if (!MSFeedParse::thisMSFErrorHandler) {
        MSSelectionErrorHandler tt;
        setErrorHandler(FEED_EXPR, &tt, true);
      } else
        MSFeedParse::thisMSFErrorHandler->reset();
      break;
    }
    case STATE_EXPR: {
      if (!MSStateParse::thisMSSErrorHandler) {
        MSSelectionErrorHandler tt;
        setErrorHandler(STATE_EXPR, &tt, true);
      } else
        MSStateParse::thisMSSErrorHandler->reset();
      break;
    }
    case SPW_EXPR: {
      if (!MSSpwParse::thisMSSpwErrorHandler) {
        MSSSpwErrorHandler tt;
        setErrorHandler(SPW_EXPR, &tt, true /*overRide*/);
      } else
        MSSpwParse::thisMSSpwErrorHandler->reset();
      break;
    }

    default:
      throw(MSSelectionError(std::string("Wrong MSExprType in MSSelection::initErrorHandler()")));
      break;
  };
}
//----------------------------------------------------------------------------

TableExprNode MSSelection::toTableExprNode(MSSelectableTable* msLike) {
  // Convert the MS selection to a TableExprNode object,
  // representing a TaQL selection in C++.
  // Input:
  //    msLike           const MSSelectableTable&  MeasurementSet or CalTable
  //                                               to bind TaQL
  // Output:
  //    toTableExprNode  TableExprNode             Table expression node
  //
  // Interpret all expressions and produce a consolidated TEN.
  //
  if (fullTEN_p.isNull() == false) return fullTEN_p;

  const MeasurementSet* ms = getMS(msLike);
  resetMS(*ms);
  toTENCalled_p = true;
  //    ms_p = msLike->asMS();

  TableExprNode condition;

  // Reset existing error handlers (EH).
  //
  // The default EHs are installed in the constructors or via call
  // to setErrorHandler() by the client code.  The following calls
  // to initErrorHandler() will resets the existing error handler
  // before initiating the parsing cycle.
  initErrorHandler(ANTENNA_EXPR);
  initErrorHandler(STATE_EXPR);
  initErrorHandler(SPW_EXPR);
  initErrorHandler(FEED_EXPR);

  try {
    for (unsigned int i = 0; i < exprOrder_p.nelements(); i++) {
      TableExprNode node;
      switch (exprOrder_p[i]) {
        case ANTENNA_EXPR: {
          if (antennaExpr_p != "") {
            antenna1IDs_p.resize(0);
            antenna2IDs_p.resize(0);
            baselineIDs_p.resize(0, 2);
            node = msAntennaGramParseCommand(*msLike, antennaExpr_p, antenna1IDs_p, antenna2IDs_p,
                                             baselineIDs_p);
          }
          // if(antennaExpr_p != "")
          //   {
          //     TableExprNode col1AsTEN = msLike->col(msLike->columnName(MS::ANTENNA1)),
          // 	col2AsTEN = msLike->col(msLike->columnName(MS::ANTENNA2));

          //     antenna1IDs_p.resize(0);
          //     antenna2IDs_p.resize(0);
          //     baselineIDs_p.resize(0,2);
          //     node = msAntennaGramParseCommand(msLike->antenna(),
          // 				       col1AsTEN, col2AsTEN, antennaExpr_p,
          // 				       antenna1IDs_p, antenna2IDs_p, baselineIDs_p);
          //   }
          break;
        }
        case FIELD_EXPR: {
          if (fieldExpr_p != "") {
            fieldIDs_p.resize(0);

            TableExprNode colAsTEN = msLike->col(msLike->columnName(MS::FIELD_ID));
            node = msFieldGramParseCommand(msLike->field(), colAsTEN, fieldExpr_p, fieldIDs_p);
          }
          break;
        }
        case SPW_EXPR: {
          if (spwExpr_p != "") {
            TableExprNode colAsTEN = msLike->col(msLike->columnName(MS::DATA_DESC_ID));
            spwIDs_p.resize(0);
            if (msSpwGramParseCommand(msLike->spectralWindow(), msLike->dataDescription(), colAsTEN,
                                      spwExpr_p, spwIDs_p, chanIDs_p, spwDDIDs_p) == 0)
              node = *(msSpwGramParseNode());
          }
          break;
        }
        case SCAN_EXPR: {
          TableExprNode colAsTEN = msLike->col(msLike->columnName(MS::SCAN_NUMBER));
          scanIDs_p.resize(0);
          if (scanExpr_p != "")
            node = msScanGramParseCommand(ms, colAsTEN, scanExpr_p, scanIDs_p, maxScans_p);
          break;
        }
        case OBSERVATION_EXPR: {
          TableExprNode colAsTEN = msLike->col(msLike->columnName(MS::OBSERVATION_ID));
          observationIDs_p.resize(0);
          if (observationExpr_p != "")
            node = msObservationGramParseCommand(ms, msLike->observation(), colAsTEN,
                                                 observationExpr_p, observationIDs_p);
          break;
        }
        case ARRAY_EXPR: {
          arrayIDs_p.resize(0);
          if (arrayExpr_p != "")
            node = msArrayGramParseCommand(ms, arrayExpr_p, arrayIDs_p, maxArray_p);
          break;
        }
        case FEED_EXPR: {
          if (feedExpr_p != "") {
            feed1IDs_p.resize(0);
            feed2IDs_p.resize(0);
            feedPairIDs_p.resize(0, 2);
            node = msFeedGramParseCommand(ms, feedExpr_p, feed1IDs_p, feed2IDs_p, feedPairIDs_p);
          }
          break;
        }
        case UVDIST_EXPR: {
          selectedUVRange_p.resize(2, 0);
          selectedUVUnits_p.resize(0);
          if (uvDistExpr_p != "" &&
              msUvDistGramParseCommand(ms, uvDistExpr_p, selectedUVRange_p, selectedUVUnits_p) == 0)
            node = *(msUvDistGramParseNode());
          break;
        }
        case TAQL_EXPR: {
          if (taqlExpr_p != "") {
            node = RecordGram::parse(*msLike->table(), taqlExpr_p);
          }
          break;
        }
        case POLN_EXPR: {
          // This expression is a pure in-row selection.  No
          // need to add to the tree of TENs (the condition
          // variable).
          if (polnExpr_p != "") {
            msPolnGramParseCommand(ms, polnExpr_p, node, ddIDs_p, selectedPolMap_p,
                                   selectedSetupMap_p);
          }
          break;
        }
        case STATE_EXPR: {
          stateObsModeIDs_p.resize(0);
          if (stateExpr_p != "" &&
              msStateGramParseCommand(ms, stateExpr_p, stateObsModeIDs_p) == 0) {
            node = *(msStateGramParseNode());
            if (stateObsModeIDs_p.nelements() == 0)
              throw(MSSelectionStateError("No match found for state expression: " + stateExpr_p));
          }
          break;
        }
        case NO_EXPR:
          break;
        default:
          break;
      }  // Switch

      condition = condition && node;
    }  // For
    //
    // Now parse the time expression.  Internally use the condition
    // generated so far to find the first logical row to use to get
    // value of the wild-card fields in the time expression.
    //
    selectedTimesList_p.resize(3, 0);

    const TableExprNode* timeNode = nullptr;
    TableExprNode colAsTEN = msLike->col(msLike->columnName(MS::TIME));
    MSSelectableMainColumn* mainColInterface = msLike->mainColumns();
    // MSMainColInterface msMainColInterface;
    // msMainColInterface.init(*(msLike->table()));

    if (timeExpr_p != "" &&
        // msTimeGramParseCommand(ms, timeExpr_p, condition, selectedTimesList_p) == 0)
        msTimeGramParseCommand(ms, timeExpr_p, colAsTEN, *mainColInterface, condition,
                               selectedTimesList_p) == 0)
      timeNode = msTimeGramParseNode();

    //
    // Add the time-expression TEN to the condition
    //
    if (timeNode && !timeNode->isNull()) {
      if (condition.isNull())
        condition = *timeNode;
      else
        condition = condition && *timeNode;
    }

    fullTEN_p = condition;
  } catch (std::exception& x) {
    runErrorHandler();
    deleteNodes();
    // deleteErrorHandlers();
    throw;
  }

  runErrorHandler();
  deleteNodes();
  // deleteErrorHandlers();
  return condition;
}

TableExprNode MSSelection::toTableExprNode(const MeasurementSet* ms) {
  // Convert the MS selection to a TableExprNode object,
  // representing a TaQL selection in C++.
  // Input:
  //    ms               const MeasurementSet&     MeasurementSet to bind TaQL
  // Output:
  //    toTableExprNode  TableExprNode             Table expression node
  //
  // Interpret all expressions in the MS selection
  //
  // This method now is purely for backwards compatibility reasons.
  // Its usage is discouraged.
  //
  // The original code using old-styled interface to the various
  // parsers is available as comments in r19937 in the SVN repos.
  //
  if (fullTEN_p.isNull() == false) return fullTEN_p;

  MSInterface msLike(*ms);
  return toTableExprNode(&msLike);
}

//----------------------------------------------------------------------------
void MSSelection::setErrorHandler(const MSExprType type, MSSelectionErrorHandler* mssEH,
                                  const bool overRide) {
  //
  // We make a copy (clone) of the supplied error handler pointer
  // and manage that pointer internally.  This means that the
  // supplied error handler must be set up before being passed here.
  //
  switch (type) {
    case ANTENNA_EXPR: {
      if (overRide || !MSAntennaParse::thisMSAErrorHandler) {
        if (mssEH == NULL) {
          MSAntennaParse::thisMSAErrorHandler.reset();
        } else {
          MSAntennaParse::thisMSAErrorHandler.reset(mssEH->clone());
        }
      }
      break;
    }
    case FEED_EXPR: {
      if (overRide || !MSFeedParse::thisMSFErrorHandler) {
        if (mssEH == NULL) {
          MSFeedParse::thisMSFErrorHandler.reset();
        } else {
          MSFeedParse::thisMSFErrorHandler.reset(mssEH->clone());
        }
      }
      break;
    }
    case STATE_EXPR: {
      if (overRide || !MSStateParse::thisMSSErrorHandler) {
        if (mssEH == NULL) {
          MSStateParse::thisMSSErrorHandler.reset();
        } else {
          MSStateParse::thisMSSErrorHandler.reset(mssEH->clone());
        }
      }
      break;
    }
    case SPW_EXPR: {
      if (overRide || !MSSpwParse::thisMSSpwErrorHandler) {
        if (mssEH == NULL) {
          MSSpwParse::thisMSSpwErrorHandler.reset();
        } else {
          MSSpwParse::thisMSSpwErrorHandler.reset(mssEH->clone());
        }
      }
      break;
    }
    default:
      throw(MSSelectionError(std::string("Wrong MSExprType in MSSelection::setErrorHandler()")));
  };
}

//----------------------------------------------------------------------------
void MSSelection::runErrorHandler() {
  if (MSAntennaParse::thisMSAErrorHandler->nMessages() > 0) {
    MSSelectionAntennaParseError msAntException(std::string(""));
    MSAntennaParse::thisMSAErrorHandler->handleError(msAntException);
  }

  if (MSFeedParse::thisMSFErrorHandler->nMessages() > 0) {
    MSSelectionFeedParseError msFeedException(std::string(""));
    MSFeedParse::thisMSFErrorHandler->handleError(msFeedException);
  }

  if (MSStateParse::thisMSSErrorHandler->nMessages() > 0) {
    MSSelectionStateParseError msStateException(std::string(""));
    MSStateParse::thisMSSErrorHandler->handleError(msStateException);
  }

  if (MSSpwParse::thisMSSpwErrorHandler->nMessages() > 0) {
    MSSelectionSpwParseError msSpwException(std::string(""));
    MSSpwParse::thisMSSpwErrorHandler->handleError(msSpwException);
  }
}

//----------------------------------------------------------------------------
bool MSSelection::getSelectedMS(MeasurementSet& selectedMS, const std::string& outMSName) {
  if (fullTEN_p.isNull()) fullTEN_p = toTableExprNode(ms_p);
  if ((ms_p == NULL) || ms_p->isNull())
    throw(
        MSSelectionError("MSSelection::getSelectedMS() called without setting the parent MS.\n"
                         "Hint: Need to use MSSelection::resetMS() perhaps?"));
  //    return baseGetSelectedMS_p(selectedMS, *ms_p, fullTEN_p, outMSName);
  return getSelectedTable(selectedMS, *ms_p, fullTEN_p, outMSName);
}

//----------------------------------------------------------------------------

bool MSSelection::exprIsNull(const MSExprType type) {
  bool exprIsNull = false;
  if (type == NO_EXPR)
    for (unsigned int i = 0; i < exprOrder_p.nelements(); i++) {
      exprIsNull = (antennaExpr_p == "") && (feedExpr_p == "") && (fieldExpr_p == "") &&
                   (spwExpr_p == "") && (scanExpr_p == "") && (arrayExpr_p == "") &&
                   (timeExpr_p == "") && (uvDistExpr_p == "") && (taqlExpr_p == "") &&
                   (polnExpr_p == "") && (stateExpr_p == "") && (observationExpr_p == "");
    }
  else {
    switch (type) {
      case ANTENNA_EXPR:
        exprIsNull = (antennaExpr_p == "");
        break;
      case FEED_EXPR:
        exprIsNull = (feedExpr_p == "");
        break;
      case FIELD_EXPR:
        exprIsNull = (fieldExpr_p == "");
        break;
      case SPW_EXPR:
        exprIsNull = (spwExpr_p == "");
        break;
      case SCAN_EXPR:
        exprIsNull = (scanExpr_p == "");
        break;
      case ARRAY_EXPR:
        exprIsNull = (arrayExpr_p == "");
        break;
      case TIME_EXPR:
        exprIsNull = (timeExpr_p == "");
        break;
      case UVDIST_EXPR:
        exprIsNull = (uvDistExpr_p == "");
        break;
      case TAQL_EXPR:
        exprIsNull = (taqlExpr_p == "");
        break;
      case POLN_EXPR:
        exprIsNull = (polnExpr_p == "");
        break;
      case STATE_EXPR:
        exprIsNull = (stateExpr_p == "");
        break;
      case OBSERVATION_EXPR:
        exprIsNull = (observationExpr_p == "");
        break;
      default:;
    };
  }
  return exprIsNull;
}

//----------------------------------------------------------------------------
//
// Forst the setting of the static error handlers to a known state
// (NULL)
//
void MSSelection::clearErrorHandlers() {
  setErrorHandler(STATE_EXPR, NULL, true);
  setErrorHandler(SPW_EXPR, NULL, true);
  setErrorHandler(ANTENNA_EXPR, NULL, true);
  setErrorHandler(FEED_EXPR, NULL, true);
}
//----------------------------------------------------------------------------
void MSSelection::clear(const MSExprType type) {
  if (type == NO_EXPR) {
    antennaExpr_p = "";
    feedExpr_p = "";
    fieldExpr_p = "";
    spwExpr_p = "";
    scanExpr_p = "";
    arrayExpr_p = "";
    timeExpr_p = "";
    uvDistExpr_p = "";
    taqlExpr_p = "";
    polnExpr_p = "";
    stateExpr_p = "";
    observationExpr_p = "";
    exprOrder_p = Vector<int>(MAX_EXPR, int(NO_EXPR));
  } else {
    for (unsigned int i = 0; i < exprOrder_p.nelements(); i++)
      if (exprOrder_p[i] == type) {
        exprOrder_p[i] = NO_EXPR;
        switch (type) {
          case ANTENNA_EXPR:
            antennaExpr_p = "";
            break;
          case FEED_EXPR:
            feedExpr_p = "";
            break;
          case FIELD_EXPR:
            fieldExpr_p = "";
            break;
          case SPW_EXPR:
            spwExpr_p = "";
            break;
          case SCAN_EXPR:
            scanExpr_p = "";
            break;
          case ARRAY_EXPR:
            arrayExpr_p = "";
            break;
          case TIME_EXPR:
            timeExpr_p = "";
            break;
          case UVDIST_EXPR:
            uvDistExpr_p = "";
            break;
          case TAQL_EXPR:
            taqlExpr_p = "";
            break;
          case POLN_EXPR:
            polnExpr_p = "";
            break;
          case STATE_EXPR:
            stateExpr_p = "";
            break;
          case OBSERVATION_EXPR:
            observationExpr_p = "";
            break;
          default:;
        };
      }
    if (!fullTEN_p.isNull()) resetTEN();
  }
}

//----------------------------------------------------------------------------

bool MSSelection::setOrder(MSSelection::MSExprType type) {
  bool ret = false;
  for (unsigned int i = 0; i < exprOrder_p.nelements(); i++) {
    if (exprOrder_p[i] == NO_EXPR) {
      exprOrder_p[i] = type;
      ret = true;
      break;
    }
  }
  return ret;
}

//----------------------------------------------------------------------------

bool MSSelection::setAntennaExpr(const std::string& antennaExpr) {
  // Set the antenna
  // Input:
  //    antennaExpr       const std::string&  Supplementary antenna expression
  // Output to private data:
  //    antennaExpr_p     std::string    Supplementary antenna expression
  //
  if (setOrder(ANTENNA_EXPR)) {
    antennaExpr_p = antennaExpr;
    resetTEN();
    return true;
  }

  return false;
}

//----------------------------------------------------------------------------

bool MSSelection::setFeedExpr(const std::string& feedExpr) {
  // Set the feed
  // Input:
  //    feedExpr       const std::string&  Supplementary feed expression
  // Output to private data:
  //    feedExpr_p     std::string    Supplementary feed expression
  //
  if (setOrder(FEED_EXPR)) {
    feedExpr_p = feedExpr;
    resetTEN();
    return true;
  }

  return false;
}

//----------------------------------------------------------------------------

bool MSSelection::setFieldExpr(const std::string& fieldExpr) {
  // Set the field
  // Input:
  //    fieldExpr         const std::string&  Supplementary field expression
  // Output to private data:
  //    fieldExpr_p       std::string    Supplementary field expression
  //
  if (setOrder(FIELD_EXPR)) {
    fieldExpr_p = fieldExpr;
    resetTEN();
    return true;
  }

  return false;
}

//----------------------------------------------------------------------------

bool MSSelection::setSpwExpr(const std::string& spwExpr) {
  // Set the SPW
  // Input:
  //    spwExpr           const std::string&  Supplementary SPW expression
  // Output to private data:
  //    spwExpr_p         std::string    Supplementary SPW expression
  //
  if (setOrder(SPW_EXPR)) {
    spwExpr_p = spwExpr;
    resetTEN();
    return true;
  }

  return false;
}

//----------------------------------------------------------------------------

bool MSSelection::setArrayExpr(const std::string& arrayExpr) {
  // Set the array
  // Input:
  //    arrayExpr          const std::string&  Supplementary array expression
  // Output to private data:
  //    arrayExpr_p        std::string    Supplementary array expression
  //
  if (setOrder(ARRAY_EXPR)) {
    arrayExpr_p = arrayExpr;
    resetTEN();
    return true;
  }

  return false;
}

//----------------------------------------------------------------------------

bool MSSelection::setScanExpr(const std::string& scanExpr) {
  // Set the scan
  // Input:
  //    scanExpr          const std::string&  Supplementary scan expression
  // Output to private data:
  //    scanExpr_p        std::string    Supplementary scan expression
  //
  if (setOrder(SCAN_EXPR)) {
    scanExpr_p = scanExpr;
    resetTEN();
    return true;
  }

  return false;
}

//----------------------------------------------------------------------------

bool MSSelection::setObservationExpr(const std::string& observationExpr) {
  // Set the scan
  // Input:
  //    scanExpr          const std::string&  Supplementary scan expression
  // Output to private data:
  //    scanExpr_p        std::string    Supplementary scan expression
  //
  if (setOrder(OBSERVATION_EXPR)) {
    observationExpr_p = observationExpr;
    resetTEN();
    return true;
  }

  return false;
}

//----------------------------------------------------------------------------

bool MSSelection::setTimeExpr(const std::string& timeExpr) {
  // Set the time
  // Input:
  //    timeExpr          const std::string&  Supplementary time expression
  // Output to private data:
  //    timeExpr_p        std::string    Supplementary time expression
  //
  if (setOrder(TIME_EXPR)) {
    timeExpr_p = timeExpr;
    resetTEN();
    return true;
  }

  return false;
}

//----------------------------------------------------------------------------

bool MSSelection::setUvDistExpr(const std::string& uvDistExpr) {
  // Set the UV distribution
  // Input:
  //    uvdistExpr        const std::string&  Supplementary uvdist expression
  // Output to private data:
  //    uvdistExpr_p      std::string    Supplementary uvdist expression
  //
  if (setOrder(UVDIST_EXPR)) {
    uvDistExpr_p = uvDistExpr;
    resetTEN();
    return true;
  }

  return false;
}

//----------------------------------------------------------------------------

bool MSSelection::setStateExpr(const std::string& stateExpr) {
  // Set the state table Obs_mode selection expression
  // Input:
  //    stateExpr        const std::string&  Supplementary state obs_mode expression
  // Output to private data:
  //    stateExpr_p      std::string    Supplementary state obs_mode expression
  //
  if (setOrder(STATE_EXPR)) {
    stateExpr_p = stateExpr;
    resetTEN();
    return true;
  }

  return false;
}

//----------------------------------------------------------------------------

bool MSSelection::setTaQLExpr(const std::string& taqlExpr) {
  // Set the TaQL expression
  // Input:
  //    taqlExpr        const std::string&  Supplementary taql expression
  // Output to private data:
  //    taqlExpr_p      std::string    Supplementary taql expression
  //
  if (setOrder(TAQL_EXPR)) {
    taqlExpr_p = taqlExpr;
    resetTEN();
    return true;
  }

  return false;
}
//----------------------------------------------------------------------------

bool MSSelection::setPolnExpr(const std::string& polnExpr) {
  // Set the Poln expression
  // Input:
  //    polnExpr        const std::string&  Supplementary poln expression
  // Output to private data:
  //    polnExpr_p      std::string    Supplementary poln expression
  //
  if (setOrder(POLN_EXPR)) {
    polnExpr_p = polnExpr;
    resetTEN();
    return true;
  }

  return false;
}
const std::string MSSelection::getExpr(const MSExprType type) {
  std::string exprStr;
  switch (type) {
    case ANTENNA_EXPR:
      exprStr = antennaExpr_p;
      break;
    case FEED_EXPR:
      exprStr = feedExpr_p;
      break;
    case FIELD_EXPR:
      exprStr = fieldExpr_p;
      break;
    case SPW_EXPR:
      exprStr = spwExpr_p;
      break;
    case SCAN_EXPR:
      exprStr = scanExpr_p;
      break;
    case ARRAY_EXPR:
      exprStr = arrayExpr_p;
      break;
    case TIME_EXPR:
      exprStr = timeExpr_p;
      break;
    case UVDIST_EXPR:
      exprStr = uvDistExpr_p;
      break;
    case TAQL_EXPR:
      exprStr = taqlExpr_p;
      break;
    case POLN_EXPR:
      exprStr = polnExpr_p;
      break;
    case STATE_EXPR:
      exprStr = stateExpr_p;
      break;
    case OBSERVATION_EXPR:
      exprStr = observationExpr_p;
      break;
    default:;
  };
  return exprStr;
}

//----------------------------------------------------------------------------
// This function also optionally sorts the matrix of SPWIDs and
// associated channel selection indices in ascending order of
// SPWIDs.
//
Matrix<int> MSSelection::getChanList(const MeasurementSet* ms, const int defaultStep,
                                     const bool sorted) {
  if (chanIDs_p.nelements() <= 0) getTEN(ms);
  unsigned int nrows = chanIDs_p.nrow(), ncols = chanIDs_p.ncolumn();
  Matrix<int> chanIDList;
  if (nrows > 0) {
    if (sorted) {
      Vector<int> spwIDList(chanIDs_p.column(0));  // Extract the SPW IDs
      Vector<unsigned int> sortedNdx;
      //
      // Make a list of indices which will sort the chanID_p Matrix on
      // SPW ID (the first column of each row).
      //
      bool deleteit;
      Sort sort(spwIDList.getStorage(deleteit), sizeof(int));
      sort.sortKey((unsigned int)0, TpInt);
      sort.sort(sortedNdx, nrows);
      //
      // Using the sorted indices, copy from the unsorted private
      // ChaIDs_p to the output (sorted) Matrix chandIDList.
      //
      chanIDList.resize(chanIDs_p.shape());
      for (unsigned int targetRow = 0; targetRow < nrows; targetRow++)
        for (unsigned int j = 0; j < ncols; j++)
          chanIDList(targetRow, j) = chanIDs_p(sortedNdx(targetRow), j);
    } else
      chanIDList = chanIDs_p;

    for (unsigned int targetRow = 0; targetRow < nrows; targetRow++) {
      if (chanIDList(targetRow, ncols - 1) == 0) chanIDList(targetRow, ncols - 1) = defaultStep;
      // if (chanIDList(targetRow,ncols-2) == chanIDList(targetRow,ncols-3)) // Stop == Step
      //   chanIDList(targetRow,ncols-1)=0;
    }
  }

  return chanIDList;
}
//----------------------------------------------------------------------------
// This function also optionally sorts the matrix of SPWIDs and
// associated channel selection indices in ascending order of
// SPWIDs.
//
Matrix<double> MSSelection::getChanFreqList(const MeasurementSet* ms, const bool sorted) {
  LogIO log_l(LogOrigin("MSSelection", "getChanFreqList"));

  if (chanIDs_p.nelements() == 0) getTEN(ms);
  Matrix<int> chanList_l = getChanList(ms, 1, sorted);
  Matrix<double> freqList_l;
  freqList_l.resize(chanList_l.shape());

  if (chanList_l.shape()(0) == 0) return freqList_l;

  const MSSpWindowColumns msSpwSubTable(ms_p->spectralWindow());
  if (msSpwSubTable.nrow() <= (unsigned int)max(chanList_l.column(0)))
    throw(MSSelectionError(
        std::string("MSS::getChanFreqList:: Internal error:  Selected list of SPW IDs > "
                    "no. of rows in the SPECTRAL_WINDOW sub-table.")));
  int spwID;
  for (unsigned int i = 0; i < chanList_l.shape()(0); i++) {
    spwID = chanList_l(i, 0);  // First column has the SPW ID
    Array<double> chanFreq(msSpwSubTable.chanFreq()(spwID));
    double avgChanWidth = chanList_l(i, 3) * sum(msSpwSubTable.chanWidth()(spwID)) /
                          msSpwSubTable.chanWidth()(spwID).nelements();

    int validStartChan, validEndChan;
    freqList_l(i, 0) = (double)chanList_l(i, 0);  // The SPW ID
    validStartChan =
        chanList_l(i, 1);  // chanList is already verified to be within valid limts [0,nchan-1]
    validEndChan = chanList_l(i, 2);
    freqList_l(i, 1) =
        chanFreq(IPosition(1, validStartChan));  // chanFreq(IPosition(1,chanList_l(i,1))); // The
                                                 // the freq. of start channel in Hz
    freqList_l(i, 2) =
        chanFreq(IPosition(1, validEndChan));  // chanFreq(IPosition(1,chanList_l(i,2)));
                                               // // The freq. of stop channel in Hz
    freqList_l(i, 3) = avgChanWidth;           // The channel width in Hz
  }

  return freqList_l;
}
//----------------------------------------------------------------------------

void MSSelection::getChanSlices(Vector<Vector<Slice>>& chanslices, const MeasurementSet* ms,
                                const int defaultChanStep) {
  // The total number of spws
  int nspw = ms->spectralWindow().nrow();

  // Nominally empty selection for all spws
  chanslices.resize(nspw);
  chanslices.set(Vector<Slice>());

  // Get the chan selection matrix
  Matrix<int> chanmat = this->getChanList(ms, defaultChanStep);

  for (unsigned int i = 0; i < chanmat.nrow(); ++i) {
    // Reference to the current spw's slice list
    Vector<Slice>& currspwsl(chanslices(chanmat(i, 0)));

    // Add a slice element and fill it
    int islice = currspwsl.nelements();
    currspwsl.resize(islice + 1, true);
    currspwsl(islice) =
        Slice(chanmat(i, 1), (chanmat(i, 2) - chanmat(i, 1) + chanmat(i, 3)) / chanmat(i, 3),
              // chanmat(i,2)-chanmat(i,1)+1,
              chanmat(i, 3));
  }
}

//----------------------------------------------------------------------------
void MSSelection::getCorrSlices(Vector<Vector<Slice>>& corrslices, const MeasurementSet* ms) {
  // The total number of polids
  int npol = ms->polarization().nrow();

  // Nominally empty selection for all polids
  corrslices.resize(npol);
  corrslices.set(Vector<Slice>());

  // Get the corr indices as an ordered map
  std::map<int, Vector<Vector<int>>> corrmap(this->getCorrMap(ms));

  // Iterate over the ordered map to fill the slices
  for (const auto& elem : corrmap) {
    int pol = elem.first;
    Vector<int> corridx = elem.second[0];

    int ncorr = corridx.nelements();
    corrslices(pol).resize(ncorr);
    for (int i = 0; i < ncorr; ++i) corrslices(pol)(i) = Slice(corridx(i), 1, 1);
  }
}

//----------------------------------------------------------------------------

void MSSelection::fromSelectionItem(const Record& selectionItem) {
  // Convert from an input selection data item
  // Input:
  //    selectionItem     const Record&     Selection item
  // Output to private data:
  //
  // Debug print statements

  //   cout << "MSSel::fromSI, at start, selectionItem.nfields=" << selectionItem.nfields()
  //        << std::endl;
  //   for (uInt fld=0; fld<selectionItem.nfields(); fld++) {
  //     cout << "MSSel::fromGR, fld= " << fld << ", name= "
  // 	 << selectionItem.name(fld) << ", type= "
  // 	 << selectionItem.type(fld) << std::endl;
  //   }
  //   cout << "------------------------------------------------------" << std::endl;

  exprOrder_p = Vector<int>(MAX_EXPR, int(NO_EXPR));

  // Extract and set all expressions
  //
  // Antenna expression
  if (definedAndSet(selectionItem, "antenna")) {
    setAntennaExpr(selectionItem.asString("antenna"));
    //    cout << antennaExpr_p << ", antenna" << std::endl;
  }

  // Feed expression
  if (definedAndSet(selectionItem, "feed")) {
    setFieldExpr(selectionItem.asString("feed"));
    //    cout << feedExpr_p << ", feed" << std::endl;
  }

  // Field expression
  if (definedAndSet(selectionItem, "field")) {
    setFieldExpr(selectionItem.asString("field"));
    //    cout << fieldExpr_p << ", field" << std::endl;
  }

  // SPW expression
  if (definedAndSet(selectionItem, "spw")) {
    setSpwExpr(selectionItem.asString("spw"));
    //    cout << spwExpr_p << ", spw" << std::endl;
  }

  // Scan expression
  if (definedAndSet(selectionItem, "scan")) {
    setScanExpr(selectionItem.asString("scan"));
    //    cout << scanExpr_p << ", scan" << std::endl;
  }

  // Observation expression
  if (definedAndSet(selectionItem, "obsrevation")) {
    setObservationExpr(selectionItem.asString("observation"));
  }

  // Array expression
  if (definedAndSet(selectionItem, "array")) {
    setArrayExpr(selectionItem.asString("array"));
  }

  // Time expression
  if (definedAndSet(selectionItem, "time")) {
    setTimeExpr(selectionItem.asString("time"));
    //    cout << timeExpr_p << ", time" << std::endl;
  }

  // UV Distribution expression
  if (definedAndSet(selectionItem, "uvdist")) {
    setUvDistExpr(selectionItem.asString("uvdist"));
    //    cout << uvDistExpr_p << ", uvdist" << std::endl;
  }
  // Poln expression
  if (definedAndSet(selectionItem, "poln")) {
    setUvDistExpr(selectionItem.asString("poln"));
    //    cout << polnExpr_p << ", poln" << std::endl;
  }

  clearErrorHandlers();
}

bool MSSelection::definedAndSet(const Record& inpRec, const std::string& fieldName) {
  // Check if a record field is defined and not unset
  // Input:
  //    inpRec          const Record&     Input Record
  //    fieldName       const std::string&     Field name
  // Ouput:
  //    definedAndSet   Bool              true if field defined and
  //                                      not unset
  //
  bool retval = false;
  // Check if record field is defined
  if (inpRec.isDefined(fieldName)) {
    retval = true;
    // Now check if unset
    //    if (inpRec.dataType(fieldName) == TpRecord) {
    //      retval = !Unset::isUnset(inpRec.subRecord(fieldName));
    //    };
  };
  return retval;
}

//----------------------------------------------------------------------------

}  // namespace casacore
