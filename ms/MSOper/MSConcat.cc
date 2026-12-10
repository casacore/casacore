// # MSConcat.cc: A class for concatenating MeasurementSets.
// # Copyright (C) 2000,2002,2003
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

#include <casacore/ms/MSOper/MSConcat.h>
#include <casacore/casa/Arrays/Vector.h>
#include <casacore/casa/Arrays/Matrix.h>
#include <casacore/casa/Arrays/Cube.h>
#include <casacore/casa/Arrays/ArrayMath.h>
#include <casacore/casa/Containers/Block.h>
#include <casacore/casa/Containers/Record.h>
#include <casacore/casa/Containers/RecordField.h>
#include <casacore/casa/Containers/RecordFieldId.h>
#include <casacore/casa/Exceptions/Error.h>
#include <casacore/casa/Logging/LogIO.h>
#include <casacore/casa/Logging/LogOrigin.h>
#include <casacore/casa/BasicMath/Math.h>
#include <casacore/ms/MeasurementSets/MSAntenna.h>
#include <casacore/ms/MeasurementSets/MSAntennaColumns.h>
#include <casacore/ms/MeasurementSets/MSDataDescColumns.h>
#include <casacore/ms/MeasurementSets/MSFeed.h>
#include <casacore/ms/MeasurementSets/MSField.h>
#include <casacore/ms/MeasurementSets/MSFieldColumns.h>
#include <casacore/ms/MeasurementSets/MSMainColumns.h>
#include <casacore/ms/MeasurementSets/MSPolColumns.h>
#include <casacore/ms/MeasurementSets/MSSpWindowColumns.h>
#include <casacore/measures/Measures/MDirection.h>
#include <casacore/measures/Measures/MFrequency.h>
#include <casacore/measures/Measures/MeasConvert.h>
#include <casacore/measures/TableMeasures/ScalarMeasColumn.h>
#include <casacore/measures/TableMeasures/ScalarQuantColumn.h>
#include <casacore/tables/Tables/ColumnsIndex.h>
#include <casacore/tables/Tables/ScalarColumn.h>
#include <casacore/tables/Tables/TableDesc.h>
#include <casacore/tables/Tables/TableRow.h>
#include <casacore/tables/Tables/TableVector.h>
#include <casacore/tables/Tables/TabVecMath.h>
#include <casacore/tables/Tables/TableCopy.h>
#include <casacore/casa/Utilities/Assert.h>
#include <casacore/casa/BasicSL/String.h>
#include <casacore/casa/iostream.h>
#include <casacore/casa/OS/Path.h>
#include <casacore/casa/OS/Directory.h>
#include <algorithm>
#include <string>

namespace casacore {

MSConcat::MSConcat(MeasurementSet& ms)
    : MSColumns(ms), itsMS(ms), itsFixedShape(isFixedShape(ms.tableDesc())) {
  itsDirTol = Quantum<double>(1.0, "mas");
  itsFreqTol = Quantum<double>(1.0, "Hz");
  itsWeightScale = 1.;
  itsRespectForFieldName = false;
  doSource_p = false;
  doObsA_p = doObsB_p = false;
  doProcA_p = doProcB_p = false;
}

IPosition MSConcat::isFixedShape(const TableDesc& td) {
  IPosition fixedShape(0);
  bool isFixed = false;
  const Vector<std::string> hypercolumnNames = td.hypercolumnNames();
  const unsigned int nHyperCols = hypercolumnNames.nelements();
  Vector<std::string> dataColNames, coordColNames, idColNames;
  unsigned int hc = 0;
  while (isFixed == false && hc < nHyperCols) {
    td.hypercolumnDesc(hypercolumnNames(hc), dataColNames, coordColNames, idColNames);
    const unsigned int nDataCol = dataColNames.nelements();
    unsigned int dc = 0;
    while (isFixed == false && dc < nDataCol) {
      const std::string& dataColName = dataColNames(dc);
      // The order of these if conditions is important as I am trying to get
      // the biggest possible fixed shape.
      if (dataColName == MS::columnName(MS::FLAG_CATEGORY) ||
          dataColName == MS::columnName(MS::DATA) || dataColName == MS::columnName(MS::FLAG) ||
          dataColName == MS::columnName(MS::SIGMA_SPECTRUM) ||
          dataColName == MS::columnName(MS::WEIGHT_SPECTRUM) ||
          dataColName == MS::columnName(MS::CORRECTED_WEIGHT_SPECTRUM) ||
          dataColName == MS::columnName(MS::FLOAT_DATA) ||
          dataColName == MS::columnName(MS::CORRECTED_DATA) ||
          dataColName == MS::columnName(MS::MODEL_DATA) ||
          dataColName == MS::columnName(MS::LAG_DATA) || dataColName == MS::columnName(MS::SIGMA) ||
          dataColName == MS::columnName(MS::WEIGHT) ||
          dataColName == MS::columnName(MS::VIDEO_POINT)) {
        const ColumnDesc& colDesc = td.columnDesc(dataColNames(dc));
        isFixed = colDesc.isFixedShape();
        if (isFixed) fixedShape = colDesc.shape();
      }
      dc++;
    }
    hc++;
    dataColNames.resize(0);
    coordColNames.resize(0);
    idColNames.resize(0);
  }
  return fixedShape;
}

bool MSConcat::checkEphIdInField(const MSFieldColumns& otherFldCol) const {
  // test if this MS FIELD table has an ephID column
  if (!itsMS.field().actualTableDesc().isColumn(MSField::columnName(MSField::EPHEMERIS_ID))) {
    // if not, test if the other MS uses ephem objects
    bool usesEphems = false;
    for (rownr_t i = 0; i < otherFldCol.nrow(); ++i) {
      if (!otherFldCol.ephemPath(i).empty()) {
        usesEphems = true;
        break;
      }
    }
    if (usesEphems) {  // if yes, the ephID column needs to be added to this MS FIELD table
      return false;
    }
  }
  return true;
}

void MSConcat::virtualconcat(MeasurementSet& otherMS, const bool checkShapeAndCateg,
                             const std::string& obsidAndScanTableName) {
  LogIO log(LogOrigin("MSConcat", "virtualconcat", WHERE));

  bool reindexObsidAndScan = !obsidAndScanTableName.empty();

  // check if certain columns are present and set flags accordingly
  bool doCorrectedData = false, doModelData = false;
  bool doFloatData = false;

  if (itsMS.tableDesc().isColumn("FLOAT_DATA") && otherMS.tableDesc().isColumn("FLOAT_DATA"))
    doFloatData = true;
  else if (itsMS.tableDesc().isColumn("FLOAT_DATA") &&
           !otherMS.tableDesc().isColumn("FLOAT_DATA")) {
    log << itsMS.tableName() << " has FLOAT_DATA column but not " << otherMS.tableName()
        << LogIO::EXCEPTION;
    log << "Cannot concatenate these MSs yet...you may split the corrected column of the SD as a "
           "work around."
        << LogIO::EXCEPTION;
  }
  if (itsMS.tableDesc().isColumn("MODEL_DATA") && otherMS.tableDesc().isColumn("MODEL_DATA"))
    doModelData = true;
  else if (itsMS.tableDesc().isColumn("MODEL_DATA") &&
           !otherMS.tableDesc().isColumn("MODEL_DATA")) {
    log << itsMS.tableName() << " has MODEL_DATA column but not " << otherMS.tableName()
        << LogIO::EXCEPTION;
    log << "You may wish to create this column by loading " << otherMS.tableName()
        << " in imager or calibrater " << LogIO::EXCEPTION;
  }
  if (itsMS.tableDesc().isColumn("CORRECTED_DATA") &&
      otherMS.tableDesc().isColumn("CORRECTED_DATA"))
    doCorrectedData = true;
  else if (itsMS.tableDesc().isColumn("CORRECTED_DATA") &&
           !otherMS.tableDesc().isColumn("CORRECTED_DATA"))
    log << itsMS.tableName() << " has CORRECTED_DATA column but not " << otherMS.tableName()
        << LogIO::EXCEPTION;

  {
    const MSFieldColumns otherMSFCols(otherMS.field());
    if (!checkEphIdInField(otherMSFCols)) {
      log << "EPHEMERIS_ID column missing in FIELD table of MS " << itsMS.tableName()
          << LogIO::EXCEPTION;
    }
  }

  if (checkShapeAndCateg) {
    // verify that shape of the two MSs as described in POLARISATION, SPW, and DATA_DESCR
    //   is the same
    if (otherMS.nrow() > 0) {
      if (itsFixedShape.nelements() > 0) {
        const MSPolarizationColumns otherPolCols(otherMS.polarization());
        const MSSpWindowColumns otherSpwCols(otherMS.spectralWindow());
        const MSDataDescColumns otherDDCols(otherMS.dataDescription());
        const unsigned int nShapes = otherDDCols.nrow();
        for (unsigned int s = 0; s < nShapes; ++s) {
          checkShape(getShape(otherDDCols, otherSpwCols, otherPolCols, s));
        }
      }
      const MSMainColumns otherMainCols(otherMS);
      checkCategories(otherMainCols);
    }
  }

  // merge STATE
  Block<unsigned int> newStateIndices;  // INTO TABLE
  bool doState = false;
  // STATE is a required subtable but can be empty in which case the state id in the main table is
  // -1
  bool itsStateNull = (itsMS.state().isNull() || (itsMS.state().nrow() == 0));
  bool otherStateNull = (otherMS.state().isNull() || (otherMS.state().nrow() == 0));

  if (itsStateNull && otherStateNull) {
    log << LogIO::NORMAL << "No valid state tables present. Result won't have one either."
        << LogIO::POST;
  } else if (itsStateNull && !otherStateNull) {
    log << LogIO::WARN << itsMS.tableName() << " does not have a valid state table," << std::endl
        << "  the MS to be appended, however, has one. Result won't have one." << LogIO::POST;
    doState = true;  // i.e. the appended MS Main table state id will have to be set to -1
  } else if (!itsStateNull && otherStateNull) {
    log << LogIO::WARN << itsMS.tableName() << " does have a valid state table," << std::endl
        << "  the MS to be appended, however, doesn't. Result won't have one." << LogIO::POST;
    doState = true;  // i.e. itsMS Main table state id will have to be set to -1

    RowNumbers delrows(itsMS.state().nrow());
    indgen(delrows);
    itsMS.state().removeRow(RowNumbers(delrows));
  } else {  // both state tables are filled
    const rownr_t oldStateRows = itsMS.state().nrow();
    newStateIndices = copyState(otherMS.state());
    const rownr_t addedRows = itsMS.state().nrow() - oldStateRows;
    const rownr_t matchedRows = otherMS.state().nrow() - addedRows;
    log << "Added " << addedRows << " rows and matched " << matchedRows
        << " from the state subtable" << LogIO::POST;
    doState = true;  // state id entries in the main table will have to be modified for otherMS
  }

  // See if there is a SOURCE table and concatenate and reindex it
  {
    rownr_t oldSRows = itsMS.source().nrow();
    copySource(otherMS);
    if (Table::isReadable(itsMS.sourceTableName())) {
      rownr_t addedRows = itsMS.source().nrow() - oldSRows;
      if (addedRows > 0) {
        log << "Added " << addedRows << " rows to the source subtable" << LogIO::POST;
      }
    }
  }

  // DATA_DESCRIPTION
  rownr_t oldRows = itsMS.dataDescription().nrow();
  rownr_t oldSPWRows = itsMS.spectralWindow().nrow();
  const Block<unsigned int> newDDIndices =
      copySpwAndPol(otherMS.spectralWindow(), otherMS.polarization(), otherMS.dataDescription());
  {
    rownr_t addedRows = itsMS.dataDescription().nrow() - oldRows;
    rownr_t matchedRows = otherMS.dataDescription().nrow() - addedRows;
    log << "Added " << addedRows << " rows and matched " << matchedRows
        << " from the data description subtable" << LogIO::POST;
    addedRows = itsMS.spectralWindow().nrow() - oldSPWRows;
    matchedRows = otherMS.spectralWindow().nrow() - addedRows;
    log << "Added " << addedRows << " rows and matched " << matchedRows
        << " from the spectral window subtable" << LogIO::POST;
  }

  // correct the spw entries in the SOURCE table and remove redundant rows
  oldRows = itsMS.source().nrow();
  updateSource();
  if (Table::isReadable(itsMS.sourceTableName())) {
    rownr_t removedRows = oldRows - itsMS.source().nrow();
    if (removedRows > 0) {
      log << "Removed " << removedRows << " redundant rows from the source subtable" << LogIO::POST;
    }
  }

  // merge ANTENNA and FEED
  oldRows = itsMS.antenna().nrow();
  rownr_t oldFeedRows = itsMS.feed().nrow();
  const Block<unsigned int> newAntIndices = copyAntennaAndFeed(otherMS.antenna(), otherMS.feed());
  bool antIndexTrivial = true;
  for (unsigned int ii = 0; ii < newAntIndices.size(); ii++) {
    // cout << "i, newAntIndices(i) " << ii << " " << newAntIndices[ii] << std::endl;
    if (newAntIndices[ii] != ii) {
      antIndexTrivial = false;
      break;
    }
  }
  {
    rownr_t addedRows = itsMS.antenna().nrow() - oldRows;
    rownr_t matchedRows = otherMS.antenna().nrow() - addedRows;
    log << "Added " << addedRows << " rows and matched " << matchedRows
        << " from the antenna subtable" << std::endl;
    addedRows = itsMS.feed().nrow() - oldFeedRows;
    log << "Added " << addedRows << " rows to the feed subtable" << std::endl;
  }

  // FIELD
  oldRows = itsMS.field().nrow();
  const Block<unsigned int> newFldIndices = copyField(otherMS);
  {
    const rownr_t addedRows = itsMS.field().nrow() - oldRows;
    const rownr_t matchedRows = otherMS.field().nrow() - addedRows;
    log << "Added " << addedRows << " rows and matched " << matchedRows
        << " from the field subtable" << LogIO::POST;
    if (matchedRows > 0) {  // may have to consolidate SOURCE IDs
      if (updateSource2()) {
        log << "Consolidated Source IDs in the source subtable." << LogIO::POST;
      }
    }
  }

  // OBSERVATION
  copyObservation(otherMS.observation(), true);

  // PROCESSOR
  copyProcessor(otherMS.processor(), true);

  // POINTING
  if (!antIndexTrivial) {
    copyPointingB(otherMS.pointing(), newAntIndices);
  }

  // SYSCAL
  copySysCal(otherMS.sysCal(), newAntIndices);

  // WEATHER
  copyWeather(otherMS.weather(), newAntIndices);

  // GAIN_CURVE
  copyGainCurve(otherMS, newAntIndices);

  // PHASE_CAL
  copyPhaseCal(otherMS, newAntIndices);

  // EARTH_ORIENTATION
  copyEOP(otherMS);

  /////////////////////////////////////////////////////

  // copying all subtables over to otherMS
  // will need to be done when creating the MMS from the concatenated MSs

  //////////////////////////////////////////////////////

  MSMainColumns mainCols(itsMS);
  MSMainColumns otherMainCols(otherMS);

  const rownr_t otherRows = otherMS.nrow();
  const rownr_t theseRows = itsMS.nrow();

  // create column objects for those columns which potentially need to be modified

  ArrayColumn<Complex> otherData;
  ArrayColumn<float> otherFloatData;
  ArrayColumn<Complex> otherModelData, otherCorrectedData;

  if (doFloatData) {
    otherFloatData.reference(otherMainCols.floatData());
  } else {
    otherData.reference(otherMainCols.data());
  }

  if (doCorrectedData) {
    otherCorrectedData.reference(otherMainCols.correctedData());
  }
  if (doModelData) {
    otherModelData.reference(otherMainCols.modelData());
  }

  ArrayColumn<double>& otherUvw = otherMainCols.uvw();
  ArrayColumn<float>& otherWeight = otherMainCols.weight();
  ArrayColumn<float>& otherWeightSp = otherMainCols.weightSpectrum();
  ArrayColumn<float>& otherSigma = otherMainCols.sigma();
  ArrayColumn<float>& otherSigmaSp = otherMainCols.sigmaSpectrum();
  ArrayColumn<bool>& otherFlag = otherMainCols.flag();
  ArrayColumn<bool>& otherFlagCat = otherMainCols.flagCategory();

  ScalarColumn<int>& otherAnt1Col = otherMainCols.antenna1();
  ScalarColumn<int>& otherAnt2Col = otherMainCols.antenna2();
  ScalarColumn<int>& otherDDIdCol = otherMainCols.dataDescId();
  ScalarColumn<int>& otherFieldIdCol = otherMainCols.fieldId();
  ScalarColumn<int>& otherScanCol = otherMainCols.scanNumber();
  ScalarColumn<int>& otherStateIdCol = otherMainCols.stateId();
  ScalarColumn<int>& otherObsIdCol = otherMainCols.observationId();
  ScalarColumn<int>& otherProcIdCol = otherMainCols.processorId();

  ScalarColumn<int>& thisScanCol = mainCols.scanNumber();
  ScalarColumn<int>& thisStateIdCol = mainCols.stateId();
  ScalarColumn<int>& thisObsIdCol = mainCols.observationId();
  ScalarColumn<int>& thisProcIdCol = mainCols.processorId();

  Vector<int> otherAnt1;
  Vector<int> otherAnt2;

  if (!antIndexTrivial) {
    otherAnt1 = otherAnt1Col.getColumn();
    otherAnt2 = otherAnt2Col.getColumn();
  }

  Vector<int> otherDDId = otherDDIdCol.getColumn();
  Vector<int> otherFieldId = otherFieldIdCol.getColumn();
  Vector<int> otherScan = otherScanCol.getColumn();
  Vector<int> otherStateId(otherMS.nrow(), -1);
  Vector<int> otherObsIds;
  Vector<int> otherProcIds;

  if (doState && !otherStateNull) {
    otherStateId = otherStateIdCol.getColumn();
  }

  int defaultScanOffset = 0;
  std::map<int, int> scanOffsetForOid;
  std::map<int, int> encountered;
  vector<int> distinctObsIdSet;
  vector<int> minScan;
  vector<int> maxScan;

  if (reindexObsidAndScan) {
    otherObsIds = otherObsIdCol.getColumn();
    Vector<int> theseObsIds = thisObsIdCol.getColumn();
    otherProcIds = otherProcIdCol.getColumn();
    Vector<int> theseProcIds = thisProcIdCol.getColumn();
    Vector<int> theseScans = thisScanCol.getColumn();

    if (doObsA_p) {  // the obs ids changed for the first table
      for (rownr_t r = 0; r < theseRows; r++) {
        if (newObsIndexA_p.find(theseObsIds[r]) != newObsIndexA_p.end()) {  // apply change
          theseObsIds[r] = getMapValue(newObsIndexA_p, theseObsIds[r]);
        }
      }
      thisObsIdCol.putColumn(theseObsIds);
    }

    if (doProcA_p) {  // the proc ids changed for the first table
      for (unsigned int r = 0; r < theseRows; r++) {
        if (newProcIndexA_p.find(theseProcIds[r]) != newProcIndexA_p.end()) {  // apply change
          theseProcIds[r] = getMapValue(newProcIndexA_p, theseProcIds[r]);
        }
      }
      thisProcIdCol.putColumn(theseProcIds);
    }

    // SCAN NUMBER
    // find the distinct ObsIds in use in this MS
    // and the maximum scan ID in each of them

    int maxScanThis = 0;

    // read the initial values from a file if it exists
    std::ifstream ifs;
    ifs.open(obsidAndScanTableName.c_str(), ifstream::in);
    if (ifs.good()) {
      log << LogIO::NORMAL << "Reading from " << obsidAndScanTableName << LogIO::POST;
      unsigned int n;
      int tobsid, tminscan, tmaxscan;
      ifs >> n;
      for (unsigned int i = 0; i < n; i++) {
        if (ifs.good()) {
          ifs >> tobsid;
          distinctObsIdSet.push_back(tobsid);
          ifs >> tminscan;
          minScan.push_back(tminscan);
          ifs >> tmaxscan;
          maxScan.push_back(tmaxscan);
        } else {
          log << LogIO::WARN << "Error reading file " << obsidAndScanTableName << LogIO::POST;
          break;
        }
      }
      if (ifs.good()) {
        ifs >> maxScanThis;
      } else {
        log << LogIO::WARN << "Error reading file " << obsidAndScanTableName << LogIO::POST;
        log << LogIO::WARN << "Will continue with uninitialized obsid and scans information"
            << LogIO::POST;
        distinctObsIdSet.resize(0);
        minScan.resize(0);
        maxScan.resize(0);
        maxScanThis = 0;
      }
      // cout << "distinctObsIdSet " << Vector<Int>(distinctObsIdSet) << std::endl;
      // cout << "minScan " << Vector<Int>(minScan) << std::endl;
      // cout << "maxScan " << Vector<Int>(maxScan) << std::endl;
      // cout << "maxScanThis " << maxScanThis << std::endl;
    } else {
      log << LogIO::NORMAL << "Will create auxiliary file " << obsidAndScanTableName << LogIO::POST;

      // determine the values for distinctObsIdSet, minScan, maxScanThis from scratch
      for (rownr_t r = 0; r < theseRows; r++) {
        int oid = theseObsIds[r];
        int scanid = theseScans[r];
        bool found = false;
        unsigned int i;
        for (i = 0; i < distinctObsIdSet.size(); i++) {
          if (distinctObsIdSet[i] == oid) {
            found = true;
            break;
          }
        }
        if (found) {
          if (scanid < minScan[i]) {
            minScan[i] = scanid;
          }
          if (scanid > maxScan[i]) {
            maxScan[i] = scanid;
          }
        } else {
          distinctObsIdSet.push_back(oid);
          minScan.push_back(scanid);
          maxScan.push_back(scanid);
        }
        if (scanid > maxScanThis) {
          maxScanThis = scanid;
        }
      }
    }
    ifs.close();

    // set the offset added to scan numbers in each observation
    int minScanOther = min(otherScan);
    {
      defaultScanOffset = maxScanThis + 1 - minScanOther;
      if (defaultScanOffset < 0) {
        defaultScanOffset = 0;
      }
    }

    for (unsigned int i = 0; i < distinctObsIdSet.size(); i++) {
      int scanOffset;
      if (otherObsIdsWithCounterpart_p.find(distinctObsIdSet[i]) !=
              otherObsIdsWithCounterpart_p.end() &&
          i != 0) {
        // This observation is present in both this and the other MS.
        // Need to set the scanOffset based on previous observation
        scanOffset = maxScan[i - 1] + 1 - minScanOther;
      } else {
        scanOffset = minScan[i] - 1;  // assume scan numbers originally start at 1
      }
      if (scanOffset < 0) {
        log << LogIO::WARN
            << "Zero or negative scan numbers in MS. May lead to duplicate scan numbers in "
               "concatenated MS."
            << LogIO::POST;
        scanOffset = 0;
      }
      if (scanOffset == 0) {
        encountered[distinctObsIdSet[i]] = 0;  // used later to decide whether to notify user
      }
      scanOffsetForOid[distinctObsIdSet[i]] = scanOffset;
    }

  }  // end if reindexObsidAndScan

  if (doState && otherStateNull) {  // the state ids for the first table will have to be set to -1
    Vector<int> tempV(theseRows, -1);
    thisStateIdCol.putColumn(tempV);
  }

  // finished all modifications of MS Main table one

  // now start modifications of the second one

  log << LogIO::NORMAL << "Working on appended Main table ..." << LogIO::POST;

  bool copyWtSp = (!otherWeightSp.isNull()) && otherWeightSp.isDefined(0);
  bool copySgSp = (!otherSigmaSp.isNull()) && otherSigmaSp.isDefined(0);
  bool copyFlagCat = (!otherFlagCat.isNull()) && otherFlagCat.isDefined(0);

  // MAIN

  bool doWeightScale = (itsWeightScale != 1.) && (itsWeightScale != 0.);
  float sScale = 1.;  // scale for SIGMA
  if (doWeightScale) {
    sScale = 1 / sqrt(itsWeightScale);
  }

  if (reindexObsidAndScan) {
    for (rownr_t r = 0; r < otherRows; r++) {
      int oid = 0;
      if (doObsB_p && newObsIndexB_p.find(otherObsIds[r]) != newObsIndexB_p.end()) {
        // the obs ids have been changed for the table to be appended
        oid = getMapValue(newObsIndexB_p, otherObsIds[r]);
      } else {  // this OBS id didn't change
        oid = otherObsIds[r];
      }

      if (oid != otherObsIds[r]) {                                   // obsid actually changed
        if (scanOffsetForOid.find(oid) == scanOffsetForOid.end()) {  // offset not set, use default
          scanOffsetForOid[oid] = defaultScanOffset;
        }
        if (encountered.find(oid) == encountered.end() && scanOffsetForOid.at(oid) != 0) {
          log << LogIO::NORMAL << "Will offset scan numbers by " << scanOffsetForOid.at(oid)
              << " for observations with Obs ID " << oid << " in order to make scan numbers unique."
              << LogIO::POST;
          encountered[oid] = 0;
        }
        otherScan[r] = otherScan[r] + scanOffsetForOid.at(oid);
      }

      otherObsIds[r] = oid;

      int procid = 0;
      if (doProcB_p && newProcIndexB_p.find(otherProcIds[r]) != newProcIndexB_p.end()) {
        // the proc ids have been changed for the table to be appended
        procid = getMapValue(newProcIndexB_p, otherProcIds[r]);
      } else {  // this PROC id didn't change
        procid = otherProcIds[r];
      }

      otherProcIds[r] = procid;
    }

    // update or create the file with the initial values for the next concat

    int maxScanOther = 0;
    for (rownr_t r = 0; r < otherRows; r++) {
      int oid = otherObsIds[r];
      int scanid = otherScan[r];
      bool found = false;
      unsigned int i;
      for (i = 0; i < distinctObsIdSet.size(); i++) {
        if (distinctObsIdSet[i] == oid) {
          found = true;
          break;
        }
      }
      if (found) {
        if (scanid < minScan[i]) {
          minScan[i] = scanid;
        }
        if (scanid > maxScan[i]) {
          maxScan[i] = scanid;
        }
      } else {
        distinctObsIdSet.push_back(oid);
        minScan.push_back(scanid);
        maxScan.push_back(scanid);
      }
      if (scanid > maxScanOther) {
        maxScanOther = scanid;
      }
    }

    std::ofstream ofs;
    ofs.open(obsidAndScanTableName.c_str(), ofstream::out);
    if (!ofs) {
      log << LogIO::WARN << "Error opening file " << obsidAndScanTableName
          << "will continue but the next virtual concat will lack this information:" << LogIO::POST;
      log << "distinctObsIdSet " << Vector<int>(distinctObsIdSet) << std::endl;
      log << "minScan " << Vector<int>(minScan) << std::endl;
      log << "maxScan " << Vector<int>(maxScan) << std::endl;
      log << "maxScanOther " << maxScanOther << LogIO::POST;
    } else {
      log << LogIO::NORMAL << "Writing to " << obsidAndScanTableName << LogIO::POST;
      unsigned int n = distinctObsIdSet.size();
      ofs << n << std::endl;
      for (unsigned int i = 0; i < n; i++) {
        ofs << distinctObsIdSet[i] << std::endl;
        ofs << minScan[i] << std::endl;
        ofs << maxScan[i] << std::endl;
      }
      ofs << maxScanOther
          << std::endl;  // note: this max is determined after the modification of scanOther
    }
    ofs.close();
  }

  if (doState) {
    for (rownr_t r = 0; r < otherRows; r++) {
      if (!(itsStateNull || otherStateNull)) {
        otherStateId[r] = newStateIndices[otherStateId[r]];
      }
    }
  }

  const ROMSPolarizationColumns otherPolCols(otherMS.polarization());
  const ROMSDataDescColumns otherDDCols(otherMS.dataDescription());
  int polId = -1;
  vector<int> polSwap;

  for (rownr_t r = 0; r < otherRows; r++) {
    // Determine whether we need to swap rows in the visibility matrix
    // if we change the order of the antennas.  This is done by
    // creating a mapping that makes sure the receptor numbers remain
    // correct when the antennas are swapped.
    /////uInt d = otherDDId(r);
    int p = otherDDCols.polarizationId()(otherDDId(r));
    if (p != polId) {
      const Matrix<int>& products = otherPolCols.corrProduct()(p);
      polSwap.resize(products.shape()(1));
      for (int i = 0; i < products.shape()(1); i++) {
        for (int j = 0; j < products.shape()(1); j++) {
          if (products(0, i) == products(1, j) && products(1, i) == products(0, j)) {
            polSwap[i] = j;
            break;
          }
        }
      }
      polId = p;
    }

    bool doConjugateVis = false;

    if (!antIndexTrivial) {
      int newA1 = newAntIndices[otherAnt1[r]];
      int newA2 = newAntIndices[otherAnt2[r]];

      if (newA1 > newA2) {  // swap indices and multiply UVW by -1
        // cout << "   corrected order r: " << r << " " << newA2 << " " << newA1 << std::endl;
        otherAnt1[r] = newA2;
        otherAnt2[r] = newA1;
        Array<double> newUvw;
        newUvw.assign(otherUvw(r));
        // cout << "   old UVW " << newUvw;
        newUvw *= -1.;
        // cout << ", new UVW " << newUvw << std::endl;
        otherUvw.put(r, newUvw);
        doConjugateVis = true;
      } else {
        otherAnt1[r] = newA1;
        otherAnt2[r] = newA2;
      }
    }

    if (itsChanReversed[otherDDId[r]]) {
      Vector<int> datShape;
      Matrix<Complex> reversedData;
      Matrix<float> reversedFloatData;
      Matrix<Complex> swappedData;
      if (doFloatData) {
        datShape = otherFloatData.shape(r).asVector();
        reversedFloatData.resize(datShape[0], datShape[1]);
      } else {
        datShape = otherData.shape(r).asVector();
        reversedData.resize(datShape[0], datShape[1]);
      }
      Matrix<Complex> reversedCorrData(datShape[0], datShape[1]);
      Matrix<Complex> reversedModData(datShape[0], datShape[1]);
      for (int k1 = 0; k1 < datShape[0]; ++k1) {
        for (int k2 = 0; k2 < datShape[1]; ++k2) {
          if (doFloatData) {
            reversedFloatData(k1, k2) =
                (Matrix<float>(otherFloatData(r)))(k1, datShape[1] - 1 - k2);
          } else {
            reversedData(k1, k2) = (Matrix<Complex>(otherData(r)))(k1, datShape[1] - 1 - k2);
          }
          if (doModelData) {
            reversedModData(k1, k2) =
                (Matrix<Complex>(otherModelData(r)))(k1, datShape[1] - 1 - k2);
          }
          if (doCorrectedData) {
            reversedCorrData(k1, k2) =
                (Matrix<Complex>(otherCorrectedData(r)))(k1, datShape[1] - 1 - k2);
          }
        }
      }
      if (doFloatData) {
        otherFloatData.put(r, reversedFloatData);
      } else {
        if (doConjugateVis) {
          swappedData.resize(datShape[0], datShape[1]);
          for (int p = 0; p < datShape[0]; p++) {
            swappedData.row(p) = (Matrix<Complex>(reversedData)).row(polSwap[p]);
          }
          otherData.put(r, conj(swappedData));
        } else {
          otherData.put(r, reversedData);
        }
      }
      if (doCorrectedData) {
        if (doConjugateVis) {
          swappedData.resize(datShape[0], datShape[1]);
          for (int p = 0; p < datShape[0]; p++) {
            swappedData.row(p) = (Matrix<Complex>(reversedCorrData)).row(polSwap[p]);
          }
          otherCorrectedData.put(r, conj(swappedData));
        } else {
          otherCorrectedData.put(r, reversedCorrData);
        }
      }
      if (doModelData) {
        if (doConjugateVis) {
          swappedData.resize(datShape[0], datShape[1]);
          for (int p = 0; p < datShape[0]; p++) {
            swappedData.row(p) = (Matrix<Complex>(reversedModData)).row(polSwap[p]);
          }
          otherModelData.put(r, conj(swappedData));
        } else {
          otherModelData.put(r, reversedModData);
        }
      }
    } else {  // no reversal
      Vector<int> datShape;
      Matrix<Complex> swappedData;
      if (!doFloatData) {
        if (doConjugateVis) {  // conjugate because order of antennas was reversed
          datShape = otherData.shape(r).asVector();
          swappedData.resize(datShape[0], datShape[1]);
          for (int p = 0; p < datShape[0]; p++) {
            swappedData.row(p) = (Matrix<Complex>(otherData(r))).row(polSwap[p]);
          }
          otherData.put(r, conj(swappedData));
        }
      }
      if (doModelData) {
        if (doConjugateVis) {
          datShape = otherModelData.shape(r).asVector();
          swappedData.resize(datShape[0], datShape[1]);
          for (int p = 0; p < datShape[0]; p++) {
            swappedData.row(p) = (Matrix<Complex>(otherModelData(r))).row(polSwap[p]);
          }
          otherModelData.put(r, conj(swappedData));
        }
      }
      if (doCorrectedData) {
        if (doConjugateVis) {
          datShape = otherCorrectedData.shape(r).asVector();
          swappedData.resize(datShape[0], datShape[1]);
          for (int p = 0; p < datShape[0]; p++) {
            swappedData.row(p) = (Matrix<Complex>(otherCorrectedData(r))).row(polSwap[p]);
          }
          otherCorrectedData.put(r, conj(swappedData));
        }
      }
    }  // end if itsChanReversed

    otherDDId[r] = newDDIndices[otherDDId[r]];
    otherFieldId[r] = newFldIndices[otherFieldId[r]];

    if (doWeightScale) {
      if (doConjugateVis) {
        Vector<int> datShape = otherWeight.shape(r).asVector();
        Vector<float> swappedWeight(datShape[0]);
        for (int p = 0; p < datShape[0]; p++) {
          swappedWeight(p) = (Vector<float>(otherWeight(r)))(polSwap[p]);
        }
        otherWeight.put(r, swappedWeight * itsWeightScale);
        if (copyWtSp) {
          datShape.assign(otherWeightSp.shape(r).asVector());
          Matrix<float> swappedWeightSp(datShape[0], datShape[1]);
          for (int p = 0; p < datShape[0]; p++) {
            swappedWeightSp.row(p) = (Matrix<float>(otherWeightSp(r))).row(polSwap[p]);
          }
          otherWeightSp.put(r, swappedWeightSp * itsWeightScale);
        }
        datShape.assign(otherSigma.shape(r).asVector());
        Vector<float> swappedSigma(datShape[0]);
        for (int p = 0; p < datShape[0]; p++) {
          swappedSigma(p) = (Vector<float>(otherSigma(r)))(polSwap[p]);
        }
        otherSigma.put(r, swappedSigma * sScale);
        if (copySgSp) {
          datShape.assign(otherSigmaSp.shape(r).asVector());
          Matrix<float> swappedSigmaSp(datShape[0], datShape[1]);
          for (int p = 0; p < datShape[0]; p++) {
            swappedSigmaSp.row(p) = (Matrix<float>(otherSigmaSp(r))).row(polSwap[p]);
          }
          otherSigmaSp.put(r, swappedSigmaSp * sScale);
        }
      } else {
        otherWeight.put(r, otherWeight(r) * itsWeightScale);
        if (copyWtSp) otherWeightSp.put(r, otherWeightSp(r) * itsWeightScale);
        otherSigma.put(r, otherSigma(r) * sScale);
        if (copySgSp) otherSigmaSp.put(r, otherWeightSp(r) * sScale);
      }
    } else {
      if (doConjugateVis) {
        Vector<int> datShape = otherWeight.shape(r).asVector();
        Vector<float> swappedWeight(datShape[0]);
        for (int p = 0; p < datShape[0]; p++) {
          swappedWeight(p) = (Vector<float>(otherWeight(r)))(polSwap[p]);
        }
        otherWeight.put(r, swappedWeight);
        if (copyWtSp) {
          datShape.assign(otherWeightSp.shape(r).asVector());
          Matrix<float> swappedWeightSp(datShape[0], datShape[1]);
          for (int p = 0; p < datShape[0]; p++) {
            swappedWeightSp.row(p) = (Matrix<float>(otherWeightSp(r))).row(polSwap[p]);
          }
          otherWeightSp.put(r, swappedWeightSp);
        }
        datShape.assign(otherSigma.shape(r).asVector());
        Vector<float> swappedSigma(datShape[0]);
        for (int p = 0; p < datShape[0]; p++) {
          swappedSigma(p) = (Vector<float>(otherSigma(r)))(polSwap[p]);
        }
        otherSigma.put(r, swappedSigma);
        if (copySgSp) {
          datShape.assign(otherSigmaSp.shape(r).asVector());
          Matrix<float> swappedSigmaSp(datShape[0], datShape[1]);
          for (int p = 0; p < datShape[0]; p++) {
            swappedSigmaSp.row(p) = (Matrix<float>(otherSigmaSp(r))).row(polSwap[p]);
          }
          otherSigmaSp.put(r, swappedSigmaSp);
        }
      }
    }

    if (doConjugateVis) {
      Vector<int> datShape = otherFlag.shape(r).asVector();
      Matrix<bool> swappedFlag(datShape[0], datShape[1]);
      for (int p = 0; p < datShape[0]; p++) {
        swappedFlag.row(p) = (Matrix<bool>(otherFlag(r))).row(polSwap[p]);
      }
      otherFlag.put(r, swappedFlag);
      if (copyFlagCat) {
        datShape.assign(otherFlagCat.shape(r).asVector());
        Cube<bool> swappedFlagCat(datShape[0], datShape[1], datShape[2]);
        for (int p = 0; p < datShape[0]; p++) {
          swappedFlagCat.yzPlane(p) = (Cube<bool>(otherFlagCat(r))).yzPlane(polSwap[p]);
        }
        otherFlagCat.put(r, swappedFlagCat);
      }
    }
  }  // end for

  // write the scalar columns

  log << LogIO::NORMAL << "Writing the scalar columns ..." << LogIO::POST;

  if (!antIndexTrivial) {
    otherAnt1Col.putColumn(otherAnt1);
    otherAnt2Col.putColumn(otherAnt2);
  }
  otherDDIdCol.putColumn(otherDDId);
  otherFieldIdCol.putColumn(otherFieldId);

  if (doState && !(itsStateNull || otherStateNull)) {
    otherStateIdCol.putColumn(otherStateId);
  }

  if (reindexObsidAndScan) {
    otherScanCol.putColumn(otherScan);
    otherObsIdCol.putColumn(otherObsIds);
    otherProcIdCol.putColumn(otherProcIds);
  }

  if (doModelData) {  // update the MODEL_DATA keywords
    updateModelDataKeywords(otherMS);
  }
}

//--------------------------------------------------------------------

void MSConcat::concatenate(const MeasurementSet& otherMS, const unsigned int handling,
                           const std::string& destMSName) {
  LogIO log(LogOrigin("MSConcat", "concatenate", WHERE));

  if (destMSName.empty()) {
    log << "Appending " << otherMS.tableName() << " to " << itsMS.tableName() << std::endl
        << LogIO::POST;
  } else {
    log << "Virtually appending " << otherMS.tableName() << " to " << itsMS.tableName() << std::endl
        << LogIO::POST;
  }

  switch (handling) {
    case 0:  // normal concat
      break;
    case 1:
      log << "*** At user\'s request, MAIN table will not be concatenated!" << LogIO::POST;
      break;
    case 2:
      log << "*** At user\'s request, POINTING table will not be concatenated!" << LogIO::POST;
      break;
    case 3:
      log << "*** At user\'s request, MAIN and POINTING tables will not be concatenated!"
          << LogIO::POST;
      break;
    default:
      log << "Invalid value for handling switch: " << handling << " (valid range is 0 - 3)"
          << LogIO::EXCEPTION;
      break;
  }

  // check if certain columns are present and set flags accordingly
  bool doCorrectedData = false, doModelData = false;
  bool doFloatData = false;

  if (handling == 0 || handling == 2) {
    if (itsMS.tableDesc().isColumn("FLOAT_DATA") && otherMS.tableDesc().isColumn("FLOAT_DATA"))
      doFloatData = true;
    else if (itsMS.tableDesc().isColumn("FLOAT_DATA") &&
             !otherMS.tableDesc().isColumn("FLOAT_DATA")) {
      log << itsMS.tableName() << " has FLOAT_DATA column but not " << otherMS.tableName()
          << LogIO::EXCEPTION;
      log << "Cannot concatenate these MSs yet...you may split the corrected column of the SD as a "
             "work around."
          << LogIO::EXCEPTION;
    }
    if (itsMS.tableDesc().isColumn("MODEL_DATA") && otherMS.tableDesc().isColumn("MODEL_DATA"))
      doModelData = true;
    else if (itsMS.tableDesc().isColumn("MODEL_DATA") &&
             !otherMS.tableDesc().isColumn("MODEL_DATA")) {
      log << itsMS.tableName() << " has MODEL_DATA column but not " << otherMS.tableName()
          << LogIO::EXCEPTION;
      log << "You may wish to create this column by loading " << otherMS.tableName()
          << " in imager or calibrater " << LogIO::EXCEPTION;
    }
    if (itsMS.tableDesc().isColumn("CORRECTED_DATA") &&
        otherMS.tableDesc().isColumn("CORRECTED_DATA"))
      doCorrectedData = true;
    else if (itsMS.tableDesc().isColumn("CORRECTED_DATA") &&
             !otherMS.tableDesc().isColumn("CORRECTED_DATA"))
      log << itsMS.tableName() << " has CORRECTED_DATA column but not " << otherMS.tableName()
          << LogIO::EXCEPTION;
  }

  {
    const MSFieldColumns otherMSFCols(otherMS.field());
    if (!checkEphIdInField(otherMSFCols)) {
      log << "EPHEMERIS_ID column missing in FIELD table of MS " << itsMS.tableName()
          << LogIO::EXCEPTION;
    }
  }

  // verify that shape of the two MSs as described in POLARISATION, SPW, and DATA_DESCR
  //   is the same
  const MSMainColumns otherMainCols(otherMS);
  if (otherMS.nrow() > 0) {
    if (itsFixedShape.nelements() > 0) {
      const MSPolarizationColumns otherPolCols(otherMS.polarization());
      const MSSpWindowColumns otherSpwCols(otherMS.spectralWindow());
      const MSDataDescColumns otherDDCols(otherMS.dataDescription());
      const rownr_t nShapes = otherDDCols.nrow();
      for (rownr_t s = 0; s < nShapes; s++) {
        checkShape(getShape(otherDDCols, otherSpwCols, otherPolCols, s));
      }
    }
    checkCategories(otherMainCols);
  }

  log << LogIO::DEBUG1 << "ms shapes verified " << std::endl << LogIO::POST;

  // merge STATE
  Block<unsigned int> newStateIndices;
  bool doState = false;
  // STATE is a required subtable but can be empty in which case the state id in the main table is
  // -1
  bool itsStateNull = (itsMS.state().isNull() || (itsMS.state().nrow() == 0));
  bool otherStateNull = (otherMS.state().isNull() || (otherMS.state().nrow() == 0));

  if (itsStateNull && otherStateNull) {
    log << LogIO::NORMAL << "No valid state tables present. Result won't have one either."
        << LogIO::POST;
  } else if (itsStateNull && !otherStateNull) {
    log << LogIO::WARN << itsMS.tableName() << " does not have a valid state table," << std::endl
        << "  the MS to be appended, however, has one. Result won't have one." << LogIO::POST;
    doState = true;  // i.e. the appended MS Main table state id will have to be set to -1
  } else if (!itsStateNull && otherStateNull) {
    log << LogIO::WARN << itsMS.tableName() << " does have a valid state table," << std::endl
        << "  the MS to be appended, however, doesn't. Result won't have one." << LogIO::POST;
    doState = true;  // i.e. itsMS Main table state id will have to be set to -1

    RowNumbers delrows(itsMS.state().nrow());
    indgen(delrows);
    itsMS.state().removeRow(RowNumbers(delrows));
  } else {  // both state tables are filled
    const rownr_t oldStateRows = itsMS.state().nrow();
    newStateIndices = copyState(otherMS.state());
    const rownr_t addedRows = itsMS.state().nrow() - oldStateRows;
    const rownr_t matchedRows = otherMS.state().nrow() - addedRows;
    log << "Added " << addedRows << " rows and matched " << matchedRows
        << " from the state subtable" << LogIO::POST;
    doState = true;  // state id entries in the main table will have to be modified for otherMS
  }

  // See if there is a SOURCE table and concatenate and reindex it
  {
    rownr_t oldSRows = itsMS.source().nrow();
    copySource(otherMS);
    if (Table::isReadable(itsMS.sourceTableName())) {
      rownr_t addedRows = itsMS.source().nrow() - oldSRows;
      if (addedRows > 0) {
        log << "Added " << addedRows << " rows to the source subtable" << LogIO::POST;
      }
    }
  }

  // DATA_DESCRIPTION
  rownr_t oldRows = itsMS.dataDescription().nrow();
  rownr_t oldSPWRows = itsMS.spectralWindow().nrow();
  const Block<unsigned int> newDDIndices =
      copySpwAndPol(otherMS.spectralWindow(), otherMS.polarization(), otherMS.dataDescription());

  {
    rownr_t addedRows = itsMS.dataDescription().nrow() - oldRows;
    rownr_t matchedRows = otherMS.dataDescription().nrow() - addedRows;
    log << "Added " << addedRows << " rows and matched " << matchedRows
        << " from the data description subtable" << LogIO::POST;
    addedRows = itsMS.spectralWindow().nrow() - oldSPWRows;
    matchedRows = otherMS.spectralWindow().nrow() - addedRows;
    log << "Added " << addedRows << " rows and matched " << matchedRows
        << " from the spectral window subtable" << LogIO::POST;
  }

  // correct the spw entries in the SOURCE table and remove redundant rows
  oldRows = itsMS.source().nrow();
  updateSource();
  if (Table::isReadable(itsMS.sourceTableName())) {
    rownr_t removedRows = oldRows - itsMS.source().nrow();
    if (removedRows > 0) {
      log << "Removed " << removedRows << " redundant rows from the source subtable" << LogIO::POST;
    }
  }

  // merge ANTENNA and FEED
  oldRows = itsMS.antenna().nrow();
  rownr_t oldFeedRows = itsMS.feed().nrow();
  const Block<unsigned int> newAntIndices = copyAntennaAndFeed(otherMS.antenna(), otherMS.feed());
  {
    rownr_t addedRows = itsMS.antenna().nrow() - oldRows;
    rownr_t matchedRows = otherMS.antenna().nrow() - addedRows;
    log << "Added " << addedRows << " rows and matched " << matchedRows
        << " from the antenna subtable" << std::endl;
    addedRows = itsMS.feed().nrow() - oldFeedRows;
    log << "Added " << addedRows << " rows to the feed subtable" << std::endl;
  }

  // for(uInt ii=0; ii<newAntIndices.size(); ii++){
  //   cout << "i, newAntIndices(i) " << ii << " " << newAntIndices[ii] << std::endl;
  // }

  // FIELD
  oldRows = itsMS.field().nrow();
  const Block<unsigned int> newFldIndices = copyField(otherMS);
  {
    const rownr_t addedRows = itsMS.field().nrow() - oldRows;
    const rownr_t matchedRows = otherMS.field().nrow() - addedRows;
    log << "Added " << addedRows << " rows and matched " << matchedRows
        << " from the field subtable" << LogIO::POST;
    if (matchedRows > 0) {  // may have to consolidate SOURCE IDs
      if (updateSource2()) {
        log << "Consolidated Source IDs in the source subtable." << LogIO::POST;
      }
    }
  }

  // OBSERVATION
  copyObservation(otherMS.observation(), true);

  // PROCESSOR
  copyProcessor(otherMS.processor(), true);

  // POINTING
  if (handling < 2) {
    if (!copyPointing(otherMS.pointing(), newAntIndices)) {
      log << LogIO::WARN << "Could not merge Pointing subtables " << LogIO::POST;
    }
  } else {  // delete the POINTING table
    log << LogIO::NORMAL << "Deleting all rows in the Pointing subtable ..." << LogIO::POST;
    RowNumbers delrows(itsMS.pointing().nrow());
    indgen(delrows);
    itsMS.pointing().removeRow(RowNumbers(delrows));
  }

  // SYSCAL
  if (!copySysCal(otherMS.sysCal(), newAntIndices)) {
    log << LogIO::WARN << "Could not merge SysCal subtables " << LogIO::POST;
  }

  // WEATHER
  if (!copyWeather(otherMS.weather(), newAntIndices)) {
    log << LogIO::WARN << "Could not merge Weather subtables " << LogIO::POST;
  }

  // GAIN_CURVE
  if (!copyGainCurve(otherMS, newAntIndices)) {
    log << LogIO::WARN << "Could not merge GainCurve subtables " << LogIO::POST;
  }

  // PHASE_CAL
  if (!copyPhaseCal(otherMS, newAntIndices)) {
    log << LogIO::WARN << "Could not merge PhaseCal subtables " << LogIO::POST;
  }

  // EARTH_ORIENTATION
  if (!copyEOP(otherMS)) {
    log << LogIO::WARN << "Could not merge EOP subtables " << LogIO::POST;
  }

  //////////////////////////////////////////////////////

  MeasurementSet* destMS = nullptr;
  MeasurementSet tempMS;

  if (destMSName.empty()) {  // no destination MS was given, write to the first MS
    destMS = &itsMS;
  } else {  // copy the structure of otherMS to destMSName, then copy the subtables of itsMS to it
    std::string absNewName = Path(destMSName).absoluteName();
    {
      Table newtab = TableCopy::makeEmptyTable(absNewName, Record(), otherMS, Table::New,
                                               Table::AipsrcEndian, true,
                                               true);  // noRows
      TableCopy::copyInfo(newtab, otherMS);
      TableCopy::copySubTables(newtab, itsMS,
                               false);  // noRows==false, i.e. subtables are copied
    }
    tempMS =
        MeasurementSet(destMSName, Table::Update);  // open as the output MS for the new Main rows
    destMS = &tempMS;
  }

  // STOP HERE if Main is not to be modified
  if (handling == 1 || handling == 3) {
    return;
  }
  //////////////////////////////////////////////////////

  MSMainColumns destMainCols(*destMS);

  // I need to check that the Measures and units are the same.
  const rownr_t newRows = otherMS.nrow();
  rownr_t curRow = destMS->nrow();

  if (!destMS->canAddRow()) {
    log << LogIO::WARN << "Can't add rows to this ms!  Something is seriously wrong with "
        << destMS->tableName() << std::endl
        << LogIO::POST;
  }

  log << LogIO::DEBUG1 << "trying to add " << newRows
      << " data rows to the ms, now at: " << destMS->nrow() << std::endl
      << LogIO::POST;
  destMS->addRow(newRows);
  log << LogIO::DEBUG1 << "added " << newRows << " data rows to the ms, now at: " << destMS->nrow()
      << std::endl
      << LogIO::POST;

  // create column objects for those columns which need not be modified
  const ScalarColumn<double>& otherTime = otherMainCols.time();
  ScalarColumn<double>& thisTime = destMainCols.time();
  const ScalarColumn<double>& otherInterval = otherMainCols.interval();
  ScalarColumn<double>& thisInterval = destMainCols.interval();
  const ScalarColumn<double>& otherExposure = otherMainCols.exposure();
  ScalarColumn<double>& thisExposure = destMainCols.exposure();
  const ScalarColumn<double>& otherTimeCen = otherMainCols.timeCentroid();
  ScalarColumn<double>& thisTimeCen = destMainCols.timeCentroid();
  const ScalarColumn<int>& otherArrayId = otherMainCols.arrayId();
  ScalarColumn<int>& thisArrayId = destMainCols.arrayId();
  const ArrayColumn<bool>& otherFlag = otherMainCols.flag();
  ArrayColumn<bool>& thisFlag = destMainCols.flag();
  const ArrayColumn<bool>& otherFlagCat = otherMainCols.flagCategory();
  ArrayColumn<bool>& thisFlagCat = destMainCols.flagCategory();
  bool copyFlagCat = !(thisFlagCat.isNull() || otherFlagCat.isNull());
  copyFlagCat = copyFlagCat && thisFlagCat.isDefined(0) && otherFlagCat.isDefined(0);
  const ScalarColumn<bool>& otherFlagRow = otherMainCols.flagRow();
  ScalarColumn<bool>& thisFlagRow = destMainCols.flagRow();
  const ScalarColumn<int>& otherFeed1 = otherMainCols.feed1();
  ScalarColumn<int>& thisFeed1 = destMainCols.feed1();
  const ScalarColumn<int>& otherFeed2 = otherMainCols.feed2();
  ScalarColumn<int>& thisFeed2 = destMainCols.feed2();

  // create column objects for those columns which potentially need to be modified

  ArrayColumn<Complex> otherData;
  ArrayColumn<Complex> thisData;
  ArrayColumn<float> otherFloatData;
  ArrayColumn<float> thisFloatData;
  ArrayColumn<Complex> otherModelData, otherCorrectedData;
  ArrayColumn<Complex> thisModelData, thisCorrectedData;

  if (doFloatData) {
    thisFloatData.reference(destMainCols.floatData());
    otherFloatData.reference(otherMainCols.floatData());
  } else {
    thisData.reference(destMainCols.data());
    otherData.reference(otherMainCols.data());
  }

  if (doCorrectedData) {
    thisCorrectedData.reference(destMainCols.correctedData());
    otherCorrectedData.reference(otherMainCols.correctedData());
  }
  if (doModelData) {
    thisModelData.reference(destMainCols.modelData());
    otherModelData.reference(otherMainCols.modelData());
  }

  const ScalarColumn<int>& otherAnt1 = otherMainCols.antenna1();
  ScalarColumn<int> thisAnt1 = destMainCols.antenna1();
  const ScalarColumn<int>& otherAnt2 = otherMainCols.antenna2();
  ScalarColumn<int> thisAnt2 = destMainCols.antenna2();
  const ScalarColumn<int>& otherDDId = otherMainCols.dataDescId();
  ScalarColumn<int> thisDDId = destMainCols.dataDescId();
  const ScalarColumn<int>& otherFieldId = otherMainCols.fieldId();
  ScalarColumn<int> thisFieldId = destMainCols.fieldId();
  const ArrayColumn<double>& otherUvw = otherMainCols.uvw();
  ArrayColumn<double> thisUvw = destMainCols.uvw();
  const ArrayColumn<float>& otherWeight = otherMainCols.weight();
  ArrayColumn<float> thisWeight = destMainCols.weight();
  const ArrayColumn<float>& otherWeightSp = otherMainCols.weightSpectrum();
  ArrayColumn<float> thisWeightSp = destMainCols.weightSpectrum();
  const ArrayColumn<float>& otherSigma = otherMainCols.sigma();
  ArrayColumn<float> thisSigma = destMainCols.sigma();
  const ArrayColumn<float>& otherSigmaSp = otherMainCols.sigmaSpectrum();
  ArrayColumn<float> thisSigmaSp = destMainCols.sigmaSpectrum();

  const ScalarColumn<int>& otherScan = otherMainCols.scanNumber();
  const ScalarColumn<int>& otherStateId = otherMainCols.stateId();
  const ScalarColumn<int>& otherObsId = otherMainCols.observationId();
  const ScalarColumn<int>& otherProcId = otherMainCols.processorId();

  ScalarColumn<int> thisScan;
  ScalarColumn<int> thisStateId;
  ScalarColumn<int> thisObsId;
  ScalarColumn<int> thisProcId;

  thisScan.reference(scanNumber());
  thisStateId.reference(stateId());
  thisObsId.reference(observationId());
  thisProcId.reference(processorId());

  Vector<int> obsIds = otherObsId.getColumn();

  if (doObsA_p) {  // the obs ids changed for the first table
    Vector<int> oldObsIds = thisObsId.getColumn();
    for (rownr_t r = 0; r < curRow; r++) {
      if (newObsIndexA_p.find(oldObsIds[r]) != newObsIndexA_p.end()) {  // apply change
        thisObsId.put(r, getMapValue(newObsIndexA_p, oldObsIds[r]));
      }
    }
  }

  Vector<int> procIds = otherProcId.getColumn();

  if (doProcA_p) {  // the proc ids changed for the first table
    Vector<int> oldProcIds = thisProcId.getColumn();
    for (unsigned int r = 0; r < curRow; r++) {
      if (newProcIndexA_p.find(oldProcIds[r]) != newProcIndexA_p.end()) {  // apply change
        thisProcId.put(r, getMapValue(newProcIndexA_p, oldProcIds[r]));
      }
    }
  }

  if (doState && otherStateNull) {  // the state ids for the first table will have to be set to -1
    for (rownr_t r = 0; r < curRow; r++) {
      thisStateId.put(r, -1);
    }
  }

  // SCAN NUMBER
  // find the distinct ObsIds in use in this MS
  // and the maximum scan and minimum scan ID in each of them
  std::map<int, int> scanOffsetForOid;
  std::map<int, int> encountered;
  vector<int> distinctObsIdSet;
  vector<int> minScan;
  vector<int> maxScan;
  int maxScanThis = 0;
  for (rownr_t r = 0; r < curRow; r++) {
    int oid = thisObsId(r);
    int scanid = thisScan(r);
    bool found = false;
    unsigned int i;
    for (i = 0; i < distinctObsIdSet.size(); i++) {
      if (distinctObsIdSet[i] == oid) {
        found = true;
        break;
      }
    }
    if (found) {
      if (scanid < minScan[i]) {
        minScan[i] = scanid;
      }
      if (scanid > maxScan[i]) {
        maxScan[i] = scanid;
      }
    } else {
      distinctObsIdSet.push_back(oid);
      minScan.push_back(scanid);
      maxScan.push_back(scanid);
    }
    if (scanid > maxScanThis) {
      maxScanThis = scanid;
    }
  }
  // set the offset added to scan numbers in each observation

  int defaultScanOffset = 0;
  int minScanOther = 0;
  {
    TableVector<int> ScanTabVectOther(otherScan);
    minScanOther = min(ScanTabVectOther);
    defaultScanOffset = maxScanThis + 1 - minScanOther;
    if (defaultScanOffset < 0) {
      defaultScanOffset = 0;
    }
  }

  for (unsigned int i = 0; i < distinctObsIdSet.size(); i++) {
    int scanOffset;
    if (otherObsIdsWithCounterpart_p.find(distinctObsIdSet[i]) !=
            otherObsIdsWithCounterpart_p.end() &&
        i != 0) {
      // This observation is present in both this and the other MS.
      // Need to set the scanOffset based on previous observation
      scanOffset = maxScan[i - 1] + 1 - minScanOther;
    } else {
      scanOffset = minScan[i] - 1;  // assume scan numbers originally start at 1
    }
    if (scanOffset < 0) {
      log << LogIO::WARN
          << "Zero or negative scan numbers in MS. May lead to duplicate scan numbers in "
             "concatenated MS."
          << LogIO::POST;
      scanOffset = 0;
    }
    if (scanOffset == 0) {
      encountered[distinctObsIdSet[i]] = 0;  // used later to decide whether to notify user
    }
    scanOffsetForOid[distinctObsIdSet[i]] = scanOffset;
  }

  // finished all modifications of the MS Main table going to the first part

  // now start modifications of the second (appended) part

  thisScan.reference(destMainCols.scanNumber());
  thisStateId.reference(destMainCols.stateId());
  thisObsId.reference(destMainCols.observationId());
  thisProcId.reference(destMainCols.processorId());

  bool copyWtSp = !(thisWeightSp.isNull() || otherWeightSp.isNull());
  copyWtSp = copyWtSp && thisWeightSp.isDefined(0) && otherWeightSp.isDefined(0);
  bool copySgSp = !(thisSigmaSp.isNull() || otherSigmaSp.isNull());
  copySgSp = copySgSp && thisSigmaSp.isDefined(0) && otherSigmaSp.isDefined(0);

  // MAIN

  bool notYetFeedWarned = true;
  bool doWeightScale = (itsWeightScale != 1. && itsWeightScale > 0.);
  float sScale = 1.;  // scale for SIGMA
  if (doWeightScale) {
    sScale = 1 / sqrt(itsWeightScale);
  }

  const ROMSPolarizationColumns otherPolCols(otherMS.polarization());
  const ROMSDataDescColumns otherDDCols(otherMS.dataDescription());
  int polId = -1;
  vector<int> polSwap;

  for (rownr_t r = 0; r < newRows; r++, curRow++) {
    // Determine whether we need to swap rows in the visibility matrix
    // if we change the order of the antennas.  This is done by
    // creating a mapping that makes sure the receptor numbers remain
    // correct when the antennas are swapped.
    /////uInt d = otherDDId(r);
    int p = otherDDCols.polarizationId()(otherDDId(r));
    if (p != polId) {
      const Matrix<int>& products = otherPolCols.corrProduct()(p);
      polSwap.resize(products.shape()(1));
      for (int i = 0; i < products.shape()(1); i++) {
        for (int j = 0; j < products.shape()(1); j++) {
          if (products(0, i) == products(1, j) && products(1, i) == products(0, j)) {
            polSwap[i] = j;
            break;
          }
        }
      }
      polId = p;
    }

    int newA1 = newAntIndices[otherAnt1(r)];
    int newA2 = newAntIndices[otherAnt2(r)];
    bool doConjugateVis = false;
    if (newA1 > newA2) {  // swap indices and multiply UVW by -1
      // cout << "   corrected order r: " << r << " " << newA2 << " " << newA1 << std::endl;
      thisAnt1.put(curRow, newA2);
      thisAnt2.put(curRow, newA1);
      Array<double> newUvw;
      newUvw.assign(otherUvw(r));
      // cout << "   old UVW " << newUvw;
      newUvw *= -1.;
      // cout << ", new UVW " << newUvw << std::endl;
      thisUvw.put(curRow, newUvw);
      doConjugateVis = true;
    } else {
      thisAnt1.put(curRow, newA1);
      thisAnt2.put(curRow, newA2);
      thisUvw.put(curRow, otherUvw, r);
    }

    thisDDId.put(curRow, newDDIndices[otherDDId(r)]);
    thisFieldId.put(curRow, newFldIndices[otherFieldId(r)]);

    int oid = 0;
    if (doObsB_p && newObsIndexB_p.find(obsIds[r]) != newObsIndexB_p.end()) {
      // the obs ids have been changed for the table to be appended
      oid = getMapValue(newObsIndexB_p, obsIds[r]);
    } else {  // this OBS id didn't change
      oid = obsIds[r];
    }
    thisObsId.put(curRow, oid);

    if (oid != obsIds[r]) {                                        // obsid actually changed
      if (scanOffsetForOid.find(oid) == scanOffsetForOid.end()) {  // offset not set, use default
        scanOffsetForOid[oid] = defaultScanOffset;
      }
      if (encountered.find(oid) == encountered.end() && scanOffsetForOid.at(oid) != 0) {
        log << LogIO::NORMAL << "Will offset scan numbers by " << scanOffsetForOid.at(oid)
            << " for observations with Obs ID " << oid << " in order to make scan numbers unique."
            << LogIO::POST;
        encountered[oid] = 0;
      }
      thisScan.put(curRow, otherScan(r) + scanOffsetForOid.at(oid));
    } else {
      thisScan.put(curRow, otherScan(r));
    }

    int procid = 0;
    if (doProcB_p && newProcIndexB_p.find(procIds[r]) != newProcIndexB_p.end()) {
      // the proc ids have been changed for the table to be appended
      procid = getMapValue(newProcIndexB_p, procIds[r]);
    } else {  // this PROC id didn't change
      procid = procIds[r];
    }
    thisProcId.put(curRow, procid);

    if (doState) {
      if (itsStateNull || otherStateNull) {
        thisStateId.put(curRow, -1);
      } else {
        thisStateId.put(curRow, newStateIndices[otherStateId(r)]);
      }
    } else {
      thisStateId.put(curRow, otherStateId, r);
    }

    if (itsChanReversed[otherDDId(r)]) {
      Vector<int> datShape;
      Matrix<Complex> reversedData;
      Matrix<float> reversedFloatData;
      Matrix<Complex> swappedData;
      if (doFloatData) {
        datShape = otherFloatData.shape(r).asVector();
        reversedFloatData.resize(datShape[0], datShape[1]);
      } else {
        datShape = otherData.shape(r).asVector();
        reversedData.resize(datShape[0], datShape[1]);
      }
      Matrix<Complex> reversedCorrData(datShape[0], datShape[1]);
      Matrix<Complex> reversedModData(datShape[0], datShape[1]);
      for (int k1 = 0; k1 < datShape[0]; ++k1) {
        for (int k2 = 0; k2 < datShape[1]; ++k2) {
          if (doFloatData) {
            reversedFloatData(k1, k2) =
                (Matrix<float>(otherFloatData(r)))(k1, datShape[1] - 1 - k2);
          } else {
            reversedData(k1, k2) = (Matrix<Complex>(otherData(r)))(k1, datShape[1] - 1 - k2);
          }
          if (doModelData) {
            reversedModData(k1, k2) =
                (Matrix<Complex>(otherModelData(r)))(k1, datShape[1] - 1 - k2);
          }
          if (doCorrectedData) {
            reversedCorrData(k1, k2) =
                (Matrix<Complex>(otherCorrectedData(r)))(k1, datShape[1] - 1 - k2);
          }
        }
      }
      if (doFloatData) {
        thisFloatData.put(curRow, reversedFloatData);
      } else {
        if (doConjugateVis) {
          swappedData.resize(datShape[0], datShape[1]);
          for (int p = 0; p < datShape[0]; p++) {
            swappedData.row(p) = (Matrix<Complex>(reversedData)).row(polSwap[p]);
          }
          thisData.put(curRow, conj(swappedData));
        } else {
          thisData.put(curRow, reversedData);
        }
      }
      if (doCorrectedData) {
        if (doConjugateVis) {
          swappedData.resize(datShape[0], datShape[1]);
          for (int p = 0; p < datShape[0]; p++) {
            swappedData.row(p) = (Matrix<Complex>(reversedCorrData)).row(polSwap[p]);
          }
          thisCorrectedData.put(curRow, conj(swappedData));
        } else {
          thisCorrectedData.put(curRow, reversedCorrData);
        }
      }
      if (doModelData) {
        if (doConjugateVis) {
          swappedData.resize(datShape[0], datShape[1]);
          for (int p = 0; p < datShape[0]; p++) {
            swappedData.row(p) = (Matrix<Complex>(reversedModData)).row(polSwap[p]);
          }
          thisModelData.put(curRow, conj(swappedData));
        } else {
          thisModelData.put(curRow, reversedModData);
        }
      }
    } else {  // no reversal
      Vector<int> datShape;
      Matrix<Complex> swappedData;
      if (doFloatData) {
        thisFloatData.put(curRow, otherFloatData, r);
      } else {
        if (doConjugateVis) {  // conjugate because order of antennas was reversed
          datShape = otherData.shape(r).asVector();
          swappedData.resize(datShape[0], datShape[1]);
          for (int p = 0; p < datShape[0]; p++) {
            swappedData.row(p) = (Matrix<Complex>(otherData(r))).row(polSwap[p]);
          }
          thisData.put(curRow, conj(swappedData));
        } else {
          thisData.put(curRow, otherData, r);
        }
      }
      if (doModelData) {
        if (doConjugateVis) {
          datShape = otherModelData.shape(r).asVector();
          swappedData.resize(datShape[0], datShape[1]);
          for (int p = 0; p < datShape[0]; p++) {
            swappedData.row(p) = (Matrix<Complex>(otherModelData(r))).row(polSwap[p]);
          }
          thisModelData.put(curRow, conj(swappedData));
        } else {
          thisModelData.put(curRow, otherModelData, r);
        }
      }
      if (doCorrectedData) {
        if (doConjugateVis) {
          datShape = otherCorrectedData.shape(r).asVector();
          swappedData.resize(datShape[0], datShape[1]);
          for (int p = 0; p < datShape[0]; p++) {
            swappedData.row(p) = (Matrix<Complex>(otherCorrectedData(r))).row(polSwap[p]);
          }
          thisCorrectedData.put(curRow, conj(swappedData));
        } else {
          thisCorrectedData.put(curRow, otherCorrectedData, r);
        }
      }
    }  // end if itsChanReversed

    if (doWeightScale) {
      if (doConjugateVis) {
        Vector<int> datShape = otherWeight.shape(r).asVector();
        Vector<float> swappedWeight(datShape[0]);
        for (int p = 0; p < datShape[0]; p++) {
          swappedWeight(p) = (Vector<float>(otherWeight(r)))(polSwap[p]);
        }
        thisWeight.put(curRow, swappedWeight * itsWeightScale);
        if (copyWtSp) {
          datShape.assign(otherWeightSp.shape(r).asVector());
          Matrix<float> swappedWeightSp(datShape[0], datShape[1]);
          for (int p = 0; p < datShape[0]; p++) {
            swappedWeightSp.row(p) = (Matrix<float>(otherWeightSp(r))).row(polSwap[p]);
          }
          thisWeightSp.put(curRow, swappedWeightSp * itsWeightScale);
        }
        datShape.assign(otherSigma.shape(r).asVector());
        Vector<float> swappedSigma(datShape[0]);
        for (int p = 0; p < datShape[0]; p++) {
          swappedSigma(p) = (Vector<float>(otherSigma(r)))(polSwap[p]);
        }
        thisSigma.put(curRow, swappedSigma * sScale);
        if (copySgSp) {
          datShape.assign(otherSigmaSp.shape(r).asVector());
          Matrix<float> swappedSigmaSp(datShape[0], datShape[1]);
          for (int p = 0; p < datShape[0]; p++) {
            swappedSigmaSp.row(p) = (Matrix<float>(otherSigmaSp(r))).row(polSwap[p]);
          }
          thisSigmaSp.put(curRow, swappedSigmaSp * sScale);
        }
      } else {
        thisWeight.put(curRow, otherWeight(r) * itsWeightScale);
        if (copyWtSp) thisWeightSp.put(curRow, otherWeightSp(r) * itsWeightScale);
        thisSigma.put(curRow, otherSigma(r) * sScale);
        if (copySgSp) thisSigmaSp.put(curRow, otherSigmaSp(r) * sScale);
      }
    } else {
      if (doConjugateVis) {
        Vector<int> datShape = otherWeight.shape(r).asVector();
        Vector<float> swappedWeight(datShape[0]);
        for (int p = 0; p < datShape[0]; p++) {
          swappedWeight(p) = (Vector<float>(otherWeight(r)))(polSwap[p]);
        }
        thisWeight.put(curRow, swappedWeight);
        if (copyWtSp) {
          datShape.assign(otherWeightSp.shape(r).asVector());
          Matrix<float> swappedWeightSp(datShape[0], datShape[1]);
          for (int p = 0; p < datShape[0]; p++) {
            swappedWeightSp.row(p) = (Matrix<float>(otherWeightSp(r))).row(polSwap[p]);
          }
          thisWeightSp.put(curRow, swappedWeightSp);
        }
        datShape.assign(otherSigma.shape(r).asVector());
        Vector<float> swappedSigma(datShape[0]);
        for (int p = 0; p < datShape[0]; p++) {
          swappedSigma(p) = (Vector<float>(otherSigma(r)))(polSwap[p]);
        }
        thisSigma.put(curRow, swappedSigma);
        if (copySgSp) {
          datShape.assign(otherSigmaSp.shape(r).asVector());
          Matrix<float> swappedSigmaSp(datShape[0], datShape[1]);
          for (int p = 0; p < datShape[0]; p++) {
            swappedSigmaSp.row(p) = (Matrix<float>(otherSigmaSp(r))).row(polSwap[p]);
          }
          thisSigmaSp.put(curRow, swappedSigmaSp);
        }
      } else {
        thisWeight.put(curRow, otherWeight, r);
        if (copyWtSp) thisWeightSp.put(curRow, otherWeightSp, r);
        thisSigma.put(curRow, otherSigma, r);
        if (copySgSp) thisSigmaSp.put(curRow, otherSigmaSp, r);
      }
    }

    if (notYetFeedWarned && (otherFeed1(r) > 0 || otherFeed2(r) > 0)) {
      log << LogIO::WARN
          << "MS to be appended contains antennas with multiple feeds. Feed ID reindexing is not "
             "implemented.\n"
          << LogIO::POST;
      notYetFeedWarned = false;
    }

    if (doConjugateVis) {
      thisFeed1.put(curRow, otherFeed2, r);
      thisFeed2.put(curRow, otherFeed1, r);
    } else {
      thisFeed1.put(curRow, otherFeed1, r);
      thisFeed2.put(curRow, otherFeed2, r);
    }

    thisTime.put(curRow, otherTime, r);
    thisInterval.put(curRow, otherInterval, r);
    thisExposure.put(curRow, otherExposure, r);
    thisTimeCen.put(curRow, otherTimeCen, r);
    thisArrayId.put(curRow, otherArrayId, r);
    if (doConjugateVis) {
      Vector<int> datShape = otherFlag.shape(r).asVector();
      Matrix<bool> swappedFlag(datShape[0], datShape[1]);
      for (int p = 0; p < datShape[0]; p++) {
        swappedFlag.row(p) = (Matrix<bool>(otherFlag(r))).row(polSwap[p]);
      }
      thisFlag.put(curRow, swappedFlag);
      if (copyFlagCat) {
        datShape.assign(otherFlagCat.shape(r).asVector());
        Cube<bool> swappedFlagCat(datShape[0], datShape[1], datShape[2]);
        for (int p = 0; p < datShape[0]; p++) {
          swappedFlagCat.yzPlane(p) = (Cube<bool>(otherFlagCat(r))).yzPlane(polSwap[p]);
        }
        thisFlagCat.put(curRow, swappedFlagCat);
      }
    } else {
      thisFlag.put(curRow, otherFlag, r);
      if (copyFlagCat) thisFlagCat.put(curRow, otherFlagCat, r);
    }
    thisFlagRow.put(curRow, otherFlagRow, r);

  }  // end for

  if (doModelData) {  // update the MODEL_DATA keywords
    updateModelDataKeywords(*destMS);
  }
}

//-----------------------------------------------------------------------

void MSConcat::setTolerance(Quantum<double>& freqTol, Quantum<double>& dirTol) {
  itsFreqTol = freqTol;
  itsDirTol = dirTol;
}

void MSConcat::setWeightScale(const float weightScale) {
  if (weightScale < 0) {
    throw(AipsError(std::string("MSConcat::setWeightScale: weight scale must be >= 0.")));
  }
  itsWeightScale = weightScale;
}

void MSConcat::setRespectForFieldName(const bool respectFieldName) {
  itsRespectForFieldName = respectFieldName;
}

void MSConcat::checkShape(const IPosition& otherShape) const {
  const unsigned int nAxes = std::min(itsFixedShape.nelements(), otherShape.nelements());
  DebugAssert(nAxes > 0 && nAxes < 4, AipsError);
  if (nAxes > 1 && itsFixedShape(1) != otherShape(1)) {
    throw(AipsError(
        std::string("MSConcat::checkShapes\n") + std::string("cannot concatenate this measurement set as ") +
        std::string("it has a different number of channels\n") + std::string("and this cannot be changed")));
  }
  if (itsFixedShape(0) != otherShape(0)) {
    throw(AipsError(std::string("MSConcat::checkShapes\n") +
                    std::string("cannot concatenate this measurement set as ") +
                    std::string("it has a different number of correlations\n") +
                    std::string("and this cannot be changed")));
  }
}

IPosition MSConcat::getShape(const MSDataDescColumns& ddCols, const MSSpWindowColumns& spwCols,
                             const MSPolarizationColumns& polCols, unsigned int whichShape) {
  DebugAssert(whichShape < ddCols.nrow(), AipsError);
  const int polId = ddCols.polarizationId()(whichShape);
  DebugAssert(polId >= 0 && polId < static_cast<int>(polCols.nrow()), AipsError);
  const int spwId = ddCols.spectralWindowId()(whichShape);
  DebugAssert(spwId >= 0 && spwId < static_cast<int>(spwCols.nrow()), AipsError);
  const int nCorr = polCols.numCorr()(polId);
  DebugAssert(nCorr > 0, AipsError);
  const int nChan = spwCols.numChan()(spwId);
  DebugAssert(nChan > 0, AipsError);
  return IPosition(2, nCorr, nChan);
}

void MSConcat::checkCategories(const MSMainColumns& otherCols) const {
  LogIO os(LogOrigin("MSConcat", "checkCategories"));
  const Vector<std::string> cat = flagCategories();
  const Vector<std::string> otherCat = otherCols.flagCategories();
  const unsigned int nCat = cat.nelements();
  if (nCat != otherCat.nelements()) {
    os << LogIO::WARN << "Flag category column shape does not match in these two MSs.\n"
       << "This may not be important as Flag category is being deprecated. Will try to continue ..."
       << LogIO::POST;
    return;
  }
  for (unsigned int c = 0; c < nCat; c++) {
    if (cat(c) != otherCat(c)) {
      os << LogIO::WARN << "Flag category column shape does not match in these two MSs.\n"
         << "This may not be important as Flag category is being deprecated. Will try to continue "
            "..."
         << LogIO::POST;
      return;
    }
  }
}

bool MSConcat::copyPointing(const MSPointing& otherPoint,
                            const Block<unsigned int>& newAntIndices) {
  LogIO os(LogOrigin("MSConcat", "copyPointing"));

  bool itsPointingNull = (itsMS.pointing().isNull() || (itsMS.pointing().nrow() == 0));
  bool otherPointingNull = (otherPoint.isNull() || (otherPoint.nrow() == 0));

  if (itsPointingNull &&
      otherPointingNull) {  // neither of the two MSs do have valid pointing tables
    os << LogIO::NORMAL << "No valid pointing tables present. Result won't have one either."
       << LogIO::POST;
    return true;
  } else if (itsPointingNull && !otherPointingNull) {
    os << LogIO::WARN << itsMS.tableName() << " does not have a valid pointing table," << std::endl
       << "  the MS to be appended, however, has one. Result won't have one." << LogIO::POST;
    return false;
  } else if (!itsPointingNull && otherPointingNull) {
    os << LogIO::WARN << "MS to be appended does not have a valid pointing table, "
       << itsMS.tableName() << ", however, has one. Result won't have one." << LogIO::POST;

    RowNumbers delrows(itsMS.pointing().nrow());
    indgen(delrows);
    itsMS.pointing().removeRow(RowNumbers(delrows));

    return false;
  }

  MSPointing& point = itsMS.pointing();
  int actualRow = point.nrow() - 1;
  int origNRow = actualRow + 1;
  int rowToBeAdded = otherPoint.nrow();
  TableRow pointRow(point);
  const ROTableRow otherPointRow(otherPoint);
  for (int k = 0; k < rowToBeAdded; ++k) {
    ++actualRow;
    point.addRow();
    pointRow.put(actualRow, otherPointRow.get(k, true));
  }

  // Now reassigning antennas to the new indices of the ANTENNA table

  if (rowToBeAdded > 0) {
    MSPointingColumns pointCol(point);
    // check antenna IDs
    Vector<int> antennaIDs = pointCol.antennaId().getColumn();
    bool idsOK = true;
    int maxID = static_cast<int>(newAntIndices.nelements()) - 1;
    for (int k = origNRow; k < (origNRow + rowToBeAdded); ++k) {
      if (antennaIDs[k] < 0 || antennaIDs[k] > maxID) {
        idsOK = false;
        break;
      }
    }
    if (!idsOK) {
      os << LogIO::WARN
         << "Found invalid antenna ids in the POINTING table; the POINTING table will be emptied "
            "as it is inconsistent"
         << LogIO::POST;
      RowNumbers rowtodel(point.nrow());
      indgen(rowtodel);
      point.removeRow(RowNumbers(rowtodel));
      return false;
    }

    for (int k = origNRow; k < (origNRow + rowToBeAdded); ++k) {
      pointCol.antennaId().put(k, newAntIndices[antennaIDs[k]]);
    }
  }
  return true;
}

bool MSConcat::copyPointingB(MSPointing& otherPoint, const Block<unsigned int>& newAntIndices) {
  // prepare otherPoint such that it can be virtually concatenated later
  // (don't write the itsMS)

  LogIO os(LogOrigin("MSConcat", "copyPointing"));

  bool itsPointingNull = (itsMS.pointing().isNull() || (itsMS.pointing().nrow() == 0));
  bool otherPointingNull = (otherPoint.isNull() || (otherPoint.nrow() == 0));

  if (itsPointingNull &&
      otherPointingNull) {  // neither of the two MSs do have valid pointing tables
    os << LogIO::NORMAL << "No valid pointing tables present. Result won't have one either."
       << LogIO::POST;
    return true;
  } else if (itsPointingNull && !otherPointingNull) {
    os << LogIO::WARN << itsMS.tableName() << " does not have a valid pointing table," << std::endl
       << "  the MS to be appended, however, has one. Result won't have one." << LogIO::POST;

    RowNumbers delrows(otherPoint.nrow());
    indgen(delrows);
    otherPoint.removeRow(RowNumbers(delrows));

    return false;
  }
  //   else if(!itsPointingNull && otherPointingNull){
  //     os << LogIO::NORMAL << "MS to be appended does not have a valid pointing table, "
  //        << itsMS.tableName() << ", however, has one. Result won't have one." << LogIO::POST;

  //     RowNumbers delrows(itsMS.pointing().nrow());
  //     indgen(delrows);
  //     itsMS.pointing().removeRow(delrows);

  //     return false;

  //   }

  int rowToBeAdded = otherPoint.nrow();
  // reassigning antennas to the new indices of the ANTENNA table

  if (rowToBeAdded > 0) {
    MSPointingColumns pointCol(otherPoint);
    // check antenna IDs
    Vector<int> antennaIDs = pointCol.antennaId().getColumn();
    bool idsOK = true;
    int maxID = static_cast<int>(newAntIndices.nelements()) - 1;
    for (int k = 0; k < rowToBeAdded; k++) {
      if (antennaIDs[k] < 0 || antennaIDs[k] > maxID) {
        idsOK = false;
        break;
      } else {
        antennaIDs[k] = newAntIndices[antennaIDs[k]];
      }
    }
    if (!idsOK) {
      os << LogIO::WARN
         << "Found invalid antenna ids in the POINTING table; the POINTING table will be emptied "
            "as it is inconsistent"
         << LogIO::POST;

      RowNumbers delrows(itsMS.pointing().nrow());
      indgen(delrows);
      itsMS.pointing().removeRow(RowNumbers(delrows));

      RowNumbers rowtodel(otherPoint.nrow());
      indgen(rowtodel);
      otherPoint.removeRow(RowNumbers(rowtodel));

      return false;
    }

    pointCol.antennaId().putColumn(antennaIDs);
  }
  return true;
}

bool MSConcat::copySysCal(const MSSysCal& otherSysCal, const Block<unsigned int>& newAntIndices) {
  // uses newSPWIndex_p; to be called after copySpwAndPol

  LogIO os(LogOrigin("MSConcat", "copySysCal"));

  bool itsSysCalNull = (itsMS.sysCal().isNull() || (itsMS.sysCal().nrow() == 0));
  bool otherSysCalNull = (otherSysCal.isNull() || (otherSysCal.nrow() == 0));

  if (itsSysCalNull && otherSysCalNull) {  // neither of the two MSs do have valid syscal tables
    os << LogIO::NORMAL << "No valid syscal tables present. Result won't have one either."
       << LogIO::POST;
    return true;
  } else if (itsSysCalNull && !otherSysCalNull) {
    os << LogIO::WARN << itsMS.tableName() << " does not have a valid syscal table," << std::endl
       << "  the MS to be appended, however, has one. Result won't have one." << LogIO::POST;
    return false;
  }

  MSSysCal& sysCal = itsMS.sysCal();
  int actualRow = sysCal.nrow() - 1;
  int origNRow = actualRow + 1;
  int rowToBeAdded = otherSysCal.nrow();
  TableRow sysCalRow(sysCal);
  const ROTableRow otherSysCalRow(otherSysCal);
  for (int k = 0; k < rowToBeAdded; ++k) {
    ++actualRow;
    sysCal.addRow();
    sysCalRow.put(actualRow, otherSysCalRow.get(k, true));
  }

  // Now reassigning antennas to the new indices of the ANTENNA table

  if (rowToBeAdded > 0) {
    MSSysCalColumns sysCalCol(sysCal);
    // check antenna IDs
    Vector<int> antennaIDs = sysCalCol.antennaId().getColumn();
    bool idsOK = true;
    int maxID = static_cast<int>(newAntIndices.nelements()) - 1;
    for (int k = origNRow; k < (origNRow + rowToBeAdded); ++k) {
      if (antennaIDs[k] < 0 || antennaIDs[k] > maxID) {
        idsOK = false;
        break;
      }
    }
    if (!idsOK) {
      os << LogIO::WARN
         << "Found invalid antenna ids in the SYSCAL table; the SYSCAL table will be emptied as it "
            "is inconsistent"
         << LogIO::POST;
      RowNumbers rowtodel(sysCal.nrow());
      indgen(rowtodel);
      sysCal.removeRow(RowNumbers(rowtodel));
      return false;
    }

    for (int k = origNRow; k < (origNRow + rowToBeAdded); ++k) {
      sysCalCol.antennaId().put(k, newAntIndices[antennaIDs[k]]);
    }
  }

  // Now reassigning SPWs to the new indices of the SPECTRAL_WINDOW table

  if (doSPW_p && rowToBeAdded > 0) {
    ScalarColumn<int> spwCol(sysCal, "SPECTRAL_WINDOW_ID");
    // check SPW IDs
    Vector<int> spwIDs = spwCol.getColumn();
    bool idsOK = true;
    for (int k = origNRow; k < (origNRow + rowToBeAdded); ++k) {
      if (newSPWIndex_p.find(spwIDs[k]) == newSPWIndex_p.end()) {
        idsOK = false;
        break;
      }
    }
    if (!idsOK) {
      os << LogIO::WARN
         << "Found invalid spectral window ids in the SYSCAL table; the SYSCAL table will be "
            "emptied as it is inconsistent"
         << LogIO::POST;
      RowNumbers rowtodel(sysCal.nrow());
      indgen(rowtodel);
      sysCal.removeRow(RowNumbers(rowtodel));
      return false;
    }

    for (int k = origNRow; k < (origNRow + rowToBeAdded); ++k) {
      spwCol.put(k, getMapValue(newSPWIndex_p, spwIDs[k]));
    }
  }

  return true;
}

bool MSConcat::copyWeather(const MSWeather& otherWeather,
                           const Block<unsigned int>& newAntIndices) {
  LogIO os(LogOrigin("MSConcat", "copyWeather"));

  bool itsWeatherNull = (itsMS.weather().isNull() || (itsMS.weather().nrow() == 0));
  bool otherWeatherNull = (otherWeather.isNull() || (otherWeather.nrow() == 0));

  if (itsWeatherNull && otherWeatherNull) {  // neither of the two MSs do have valid weather tables
    os << LogIO::NORMAL << "No valid weather tables present. Result won't have one either."
       << LogIO::POST;
    return true;
  } else if (itsWeatherNull && !otherWeatherNull) {
    os << LogIO::WARN << itsMS.tableName() << " does not have a valid weather table," << std::endl
       << "  the MS to be appended, however, has one. Result won't have one." << LogIO::POST;
    return false;
  }

  MSWeather& weather = itsMS.weather();
  int actualRow = weather.nrow() - 1;
  int origNRow = actualRow + 1;
  int rowToBeAdded = otherWeather.nrow();
  TableRow weatherRow(weather);
  const ROTableRow otherWeatherRow(otherWeather);
  for (int k = 0; k < rowToBeAdded; ++k) {
    ++actualRow;
    weather.addRow();
    weatherRow.put(actualRow, otherWeatherRow.get(k, true));
  }

  // Reassign antennas to the new indices of the ANTENNA table

  if (rowToBeAdded > 0) {
    MSWeatherColumns weatherCol(weather);
    // check antenna IDs
    Vector<int> antennaIDs = weatherCol.antennaId().getColumn();
    bool idsOK = true;
    int maxID = static_cast<int>(newAntIndices.nelements()) - 1;
    for (int k = origNRow; k < (origNRow + rowToBeAdded); ++k) {
      if (antennaIDs[k] < -1 || antennaIDs[k] > maxID) {
        os << LogIO::WARN << "Found invalid antenna id " << antennaIDs[k]
           << " in the WEATHER table; the WEATHER table will be emptied as it is inconsistent"
           << LogIO::POST;
        idsOK = false;
        break;
      }
      //// the following could be commented in if a warning about undefined antenna ids was deemed
      /// useful
      // else if(antennaIDs[k] == -1){
      // 	os << LogIO::WARN
      // 	   << "Found undefined antenna ids (value -1) in the WEATHER table; these will not
      // be reindexed."
      // 	   << LogIO::POST;
      // 	break;
      // }
    }
    if (!idsOK) {
      RowNumbers rowstodel(weather.nrow());
      indgen(rowstodel);
      weather.removeRow(RowNumbers(rowstodel));
      return false;
    }

    for (int k = origNRow; k < (origNRow + rowToBeAdded); ++k) {
      if (antennaIDs[k] > -1) {
        weatherCol.antennaId().put(k, newAntIndices[antennaIDs[k]]);
      }
    }
  }

  return true;
}

bool MSConcat::copyGainCurve(const MeasurementSet& otherMS,
                             const Block<unsigned int>& newAntIndices) {
  // uses newSPWIndex_p; to be called after copySpwAndPol

  LogIO os(LogOrigin("MSConcat", "copyGainCurve"));

  bool itsGainCurveNull = (!itsMS.rwKeywordSet().isDefined("GAIN_CURVE") ||
                           (itsMS.rwKeywordSet().asTable("GAIN_CURVE").nrow() == 0));
  bool otherGainCurveNull = (!otherMS.keywordSet().isDefined("GAIN_CURVE") ||
                             (otherMS.keywordSet().asTable("GAIN_CURVE").nrow() == 0));

  if (itsGainCurveNull &&
      otherGainCurveNull) {  // neither of the two MSs do have valid gain curve tables
    os << LogIO::NORMAL << "No valid gain curve tables present. Result won't have one either."
       << LogIO::POST;
    return true;
  } else if (itsGainCurveNull && !otherGainCurveNull) {
    os << LogIO::WARN << itsMS.tableName() << " does not have a valid gain curve table,"
       << std::endl
       << "  the MS to be appended, however, has one. Result won't have one." << LogIO::POST;
    return false;
  }

  if (otherGainCurveNull) return true;

  Table gainCurve = itsMS.rwKeywordSet().asTable("GAIN_CURVE");
  Table otherGainCurve = otherMS.keywordSet().asTable("GAIN_CURVE");
  int actualRow = gainCurve.nrow() - 1;
  int origNRow = actualRow + 1;
  int rowToBeAdded = otherGainCurve.nrow();
  TableRow gainCurveRow(gainCurve);
  const ROTableRow otherGainCurveRow(otherGainCurve);
  for (int k = 0; k < rowToBeAdded; ++k) {
    ++actualRow;
    gainCurve.addRow();
    gainCurveRow.put(actualRow, otherGainCurveRow.get(k, true));
  }

  // Now reassigning antennas to the new indices of the ANTENNA table

  if (rowToBeAdded > 0) {
    ScalarColumn<int> antCol(gainCurve, "ANTENNA_ID");
    // check antenna IDs
    Vector<int> antennaIDs = antCol.getColumn();
    bool idsOK = true;
    int maxID = static_cast<int>(newAntIndices.nelements()) - 1;
    for (int k = origNRow; k < (origNRow + rowToBeAdded); ++k) {
      if (antennaIDs[k] < 0 || antennaIDs[k] > maxID) {
        idsOK = false;
        break;
      }
    }
    if (!idsOK) {
      os << LogIO::WARN
         << "Found invalid antenna ids in the GAIN_CURVE table; the GAIN_CURVE table will be "
            "emptied as it is inconsistent"
         << LogIO::POST;
      RowNumbers rowtodel(gainCurve.nrow());
      indgen(rowtodel);
      gainCurve.removeRow(RowNumbers(rowtodel));
      return false;
    }

    for (int k = origNRow; k < (origNRow + rowToBeAdded); ++k) {
      antCol.put(k, newAntIndices[antennaIDs[k]]);
    }
  }

  // Now reassigning SPWs to the new indices of the SPECTRAL_WINDOW table

  if (doSPW_p && rowToBeAdded > 0) {
    ScalarColumn<int> spwCol(gainCurve, "SPECTRAL_WINDOW_ID");
    // check SPW IDs
    Vector<int> spwIDs = spwCol.getColumn();
    bool idsOK = true;
    for (int k = origNRow; k < (origNRow + rowToBeAdded); ++k) {
      if (newSPWIndex_p.find(spwIDs[k]) == newSPWIndex_p.end()) {
        idsOK = false;
        break;
      }
    }
    if (!idsOK) {
      os << LogIO::WARN
         << "Found invalid spectral window ids in the GAIN_CURVE table; the GAIN_CURVE table will "
            "be emptied as it is inconsistent"
         << LogIO::POST;
      RowNumbers rowtodel(gainCurve.nrow());
      indgen(rowtodel);
      gainCurve.removeRow(RowNumbers(rowtodel));
      return false;
    }

    for (int k = origNRow; k < (origNRow + rowToBeAdded); ++k) {
      spwCol.put(k, getMapValue(newSPWIndex_p, spwIDs[k]));
    }
  }

  return true;
}

bool MSConcat::copyPhaseCal(const MeasurementSet& otherMS,
                            const Block<unsigned int>& newAntIndices) {
  // uses newSPWIndex_p; to be called after copySpwAndPol

  LogIO os(LogOrigin("MSConcat", "copyPhaseCal"));

  bool itsPhaseCalNull = (!itsMS.rwKeywordSet().isDefined("PHASE_CAL") ||
                          (itsMS.rwKeywordSet().asTable("PHASE_CAL").nrow() == 0));
  bool otherPhaseCalNull = (!otherMS.keywordSet().isDefined("PHASE_CAL") ||
                            (otherMS.keywordSet().asTable("PHASE_CAL").nrow() == 0));

  if (itsPhaseCalNull &&
      otherPhaseCalNull) {  // neither of the two MSs do have valid gain curve tables
    os << LogIO::NORMAL << "No valid gain curve tables present. Result won't have one either."
       << LogIO::POST;
    return true;
  } else if (itsPhaseCalNull && !otherPhaseCalNull) {
    os << LogIO::WARN << itsMS.tableName() << " does not have a valid gain curve table,"
       << std::endl
       << "  the MS to be appended, however, has one. Result won't have one." << LogIO::POST;
    return false;
  }

  if (otherPhaseCalNull) return true;

  Table phaseCal = itsMS.rwKeywordSet().asTable("PHASE_CAL");
  Table otherPhaseCal = otherMS.keywordSet().asTable("PHASE_CAL");
  int actualRow = phaseCal.nrow() - 1;
  int origNRow = actualRow + 1;
  int rowToBeAdded = otherPhaseCal.nrow();
  TableRow phaseCalRow(phaseCal);
  const ROTableRow otherPhaseCalRow(otherPhaseCal);
  for (int k = 0; k < rowToBeAdded; ++k) {
    ++actualRow;
    phaseCal.addRow();
    phaseCalRow.put(actualRow, otherPhaseCalRow.get(k, true));
  }

  // Now reassigning antennas to the new indices of the ANTENNA table

  if (rowToBeAdded > 0) {
    ScalarColumn<int> antCol(phaseCal, "ANTENNA_ID");
    // check antenna IDs
    Vector<int> antennaIDs = antCol.getColumn();
    bool idsOK = true;
    int maxID = static_cast<int>(newAntIndices.nelements()) - 1;
    for (int k = origNRow; k < (origNRow + rowToBeAdded); ++k) {
      if (antennaIDs[k] < 0 || antennaIDs[k] > maxID) {
        idsOK = false;
        break;
      }
    }
    if (!idsOK) {
      os << LogIO::WARN
         << "Found invalid antenna ids in the PHASE_CAL table; the PHASE_CAL table will be emptied "
            "as it is inconsistent"
         << LogIO::POST;
      RowNumbers rowtodel(phaseCal.nrow());
      indgen(rowtodel);
      phaseCal.removeRow(RowNumbers(rowtodel));
      return false;
    }

    for (int k = origNRow; k < (origNRow + rowToBeAdded); ++k) {
      antCol.put(k, newAntIndices[antennaIDs[k]]);
    }
  }

  // Now reassigning SPWs to the new indices of the SPECTRAL_WINDOW table

  if (doSPW_p && rowToBeAdded > 0) {
    ScalarColumn<int> spwCol(phaseCal, "SPECTRAL_WINDOW_ID");
    // check SPW IDs
    Vector<int> spwIDs = spwCol.getColumn();
    bool idsOK = true;
    for (int k = origNRow; k < (origNRow + rowToBeAdded); ++k) {
      if (newSPWIndex_p.find(spwIDs[k]) == newSPWIndex_p.end()) {
        idsOK = false;
        break;
      }
    }
    if (!idsOK) {
      os << LogIO::WARN
         << "Found invalid spectral window ids in the PHASE_CAL table; the PHASE_CAL table will be "
            "emptied as it is inconsistent"
         << LogIO::POST;
      RowNumbers rowtodel(phaseCal.nrow());
      indgen(rowtodel);
      phaseCal.removeRow(RowNumbers(rowtodel));
      return false;
    }

    for (int k = origNRow; k < (origNRow + rowToBeAdded); ++k) {
      spwCol.put(k, getMapValue(newSPWIndex_p, spwIDs[k]));
    }
  }

  return true;
}

bool MSConcat::copyEOP(const MeasurementSet& otherMS) {
  // uses newSPWIndex_p; to be called after copySpwAndPol

  LogIO os(LogOrigin("MSConcat", "copyEOP"));

  bool itsEOPNull = (!itsMS.rwKeywordSet().isDefined("EARTH_ORIENTATION") ||
                     (itsMS.rwKeywordSet().asTable("EARTH_ORIENTATION").nrow() == 0));
  bool otherEOPNull = (!otherMS.keywordSet().isDefined("EARTH_ORIENTATION") ||
                       (otherMS.keywordSet().asTable("EARTH_ORIENTATION").nrow() == 0));

  if (itsEOPNull && otherEOPNull) {  // neither of the two MSs do have valid EOP tables
    os << LogIO::DEBUG1 << "No valid EOP tables present. Result won't have one either."
       << LogIO::POST;
    return true;
  } else if (itsEOPNull && !otherEOPNull) {
    os << LogIO::WARN << itsMS.tableName() << " does not have a valid EOP table," << std::endl
       << "  the MS to be appended, however, has one. Result won't have one." << LogIO::POST;
    return false;
  }

  if (otherEOPNull) return true;

  Table eop = itsMS.rwKeywordSet().asTable("EARTH_ORIENTATION");
  Table otherEOP = otherMS.keywordSet().asTable("EARTH_ORIENTATION");
  rownr_t actualRow = eop.nrow() - 1;
  rownr_t origNRow = actualRow + 1;
  int rowToBeAdded = otherEOP.nrow();
  TableRow eopRow(eop);
  const ROTableRow otherEOPRow(otherEOP);
  for (int k = 0; k < rowToBeAdded; ++k) {
    ++actualRow;
    eop.addRow();
    eopRow.put(actualRow, otherEOPRow.get(k, true));
  }

  ScalarColumn<int> obsIdCol(eop, "OBSERVATION_ID");
  Vector<int> obsIds = obsIdCol.getColumn();

  if (doObsA_p) {
    for (rownr_t r = 0; r < origNRow; r++) {
      if (newObsIndexA_p.find(obsIds[r]) != newObsIndexA_p.end()) {
        obsIds[r] = getMapValue(newObsIndexA_p, obsIds[r]);
      }
    }
    obsIdCol.putColumn(obsIds);
  }

  if (rowToBeAdded && doObsB_p) {
    for (rownr_t r = origNRow; r < eop.nrow(); r++) {
      if (newObsIndexB_p.find(obsIds[r]) != newObsIndexB_p.end()) {
        obsIds[r] = getMapValue(newObsIndexB_p, obsIds[r]);
      }
    }
    obsIdCol.putColumn(obsIds);
  }

  return true;
}

int MSConcat::copyObservation(const MSObservation& otherObs, const bool remRedunObsId) {
  LogIO os(LogOrigin("MSConcat", "copyObservation"));

  MSObservation& obs = itsMS.observation();
  TableRow obsRow(obs);
  const ROTableRow otherObsRow(otherObs);
  newObsIndexA_p.clear();
  newObsIndexB_p.clear();
  std::map<int, int> tempObsIndex;
  std::map<int, int> tempObsIndexReverse;
  std::map<int, int> tempObsIndex2;
  doObsA_p = false;
  doObsB_p = true;

  int originalNrow = obs.nrow();  // remember the original number of rows

  // copy the new obs rows over and note new ids in map
  int actualRow = obs.nrow() - 1;
  for (rownr_t k = 0; k < otherObs.nrow(); ++k) {
    obs.addRow();
    ++actualRow;
    obsRow.put(actualRow, otherObsRow.get(k, true));
    tempObsIndex[k] = actualRow;
    tempObsIndexReverse[actualRow] = k;
  }
  if (remRedunObsId) {  // remove redundant rows
    MSObservationColumns& obsCol = observation();
    Vector<bool> rowToBeRemoved(obs.nrow(), false);
    vector<rownr_t> rowsToBeRemoved;
    for (rownr_t j = 0; j < obs.nrow(); j++) {        // loop over OBS table rows
      for (rownr_t k = j + 1; k < obs.nrow(); k++) {  // loop over remaining OBS table rows
        if (obsRowsEquivalent(obsCol, j, k)) {        // rows equivalent?
          // make entry in map for (k,j) and mark k for deletion
          tempObsIndex2[k] = j;
          if (tempObsIndexReverse.find(k) !=
              tempObsIndexReverse
                  .end()) {  // remember that the observation was already in the obs table
            otherObsIdsWithCounterpart_p[j] = k;
          }
          rowToBeRemoved(k) = true;
          rowsToBeRemoved.push_back(k);
        }
      }
    }  // end for j

    // create final maps
    // map for first table
    for (int i = 0; i < originalNrow; i++) {               // loop over rows of old first table
      if (tempObsIndex2.find(i) != tempObsIndex2.end()) {  // ID changed because of removal
        newObsIndexA_p[i] = tempObsIndex2.at(i);
        doObsA_p = true;
      }
    }
    // map for second table
    for (rownr_t i = 0; i < otherObs.nrow(); i++) {      // loop over rows of second table
      if (tempObsIndex.find(i) != tempObsIndex.end()) {  // ID changed because of addition to table
        if (tempObsIndex2.find(tempObsIndex.at(i)) !=
            tempObsIndex2.end()) {  // ID also changed because of removal
          newObsIndexB_p[i] = tempObsIndex2.at(tempObsIndex.at(i));
        } else {  // ID only changed because of addition to the table
          newObsIndexB_p[i] = tempObsIndex.at(i);
        }
      }
    }
    if (rowsToBeRemoved.size() > 0) {  // actually remove the rows
      Vector<rownr_t> rowsTBR(rowsToBeRemoved);
      obs.removeRow(rowsTBR);
    }
    os << "Added " << obs.nrow() - originalNrow << " rows and matched " << rowsToBeRemoved.size()
       << " rows in the observation subtable." << LogIO::POST;

  } else {
    // create map for second table only
    for (rownr_t i = 0; i < otherObs.nrow(); i++) {      // loop over rows of second table
      if (tempObsIndex.find(i) != tempObsIndex.end()) {  // ID changed because of addition to table
        newObsIndexB_p[i] = tempObsIndex.at(i);
      }
    }
    os << "Added " << obs.nrow() - originalNrow << " rows in the observation subtable."
       << LogIO::POST;
  }  // end if(remRedunObsId)

  return obs.nrow();
}

int MSConcat::copyProcessor(const MSProcessor& otherProc, const bool remRedunProcId) {
  LogIO os(LogOrigin("MSConcat", "copyProcessor"));

  MSProcessor& proc = itsMS.processor();
  TableRow procRow(proc);
  const ROTableRow otherProcRow(otherProc);
  newProcIndexA_p.clear();
  newProcIndexB_p.clear();
  std::map<int, int> tempProcIndex;
  std::map<int, int> tempProcIndex2;
  doProcA_p = false;
  doProcB_p = true;

  int originalNrow = proc.nrow();  // remember the original number of rows

  // copy the new proc rows over and note new ids in map
  int actualRow = proc.nrow() - 1;
  for (unsigned int k = 0; k < otherProc.nrow(); ++k) {
    proc.addRow();
    ++actualRow;
    procRow.put(actualRow, otherProcRow.get(k, true));
    tempProcIndex[k] = actualRow;
  }
  if (remRedunProcId) {  // remove redundant rows
    MSProcessorColumns& procCol = processor();
    Vector<bool> rowToBeRemoved(proc.nrow(), false);
    vector<rownr_t> rowsToBeRemoved;
    for (unsigned int j = 0; j < proc.nrow(); j++) {        // loop over PROC table rows
      for (unsigned int k = j + 1; k < proc.nrow(); k++) {  // loop over remaining PROC table rows
        if (procRowsEquivalent(procCol, j, k)) {            // rows equivalent?
          // make entry in map for (k,j) and mark k for deletion
          tempProcIndex2[k] = j;
          rowToBeRemoved(k) = true;
          rowsToBeRemoved.push_back(k);
        }
      }
    }  // end for j

    if (rowsToBeRemoved.size() <
        otherProc.nrow()) {  // there were new rows, need to determined their index, too
      unsigned int removedSoFar = 0;
      for (unsigned int j = 0; j < proc.nrow(); j++) {  // loop over PROC table rows
        if (!rowToBeRemoved(j)) {
          if (removedSoFar > 0) {
            // make entry in map for (j,j-removedSoFar), i.e. move j up by removeSoFar
            tempProcIndex2[j] = j - removedSoFar;
          }
        } else {
          removedSoFar++;
        }
      }
    }

    // create final maps
    // map for first table
    for (int i = 0; i < originalNrow; i++) {                 // loop over rows of old first table
      if (tempProcIndex2.find(i) != tempProcIndex2.end()) {  // ID changed because of removal
        newProcIndexA_p[i] = tempProcIndex2.at(i);
        doProcA_p = true;
      }
    }
    // map for second table
    for (unsigned int i = 0; i < otherProc.nrow(); i++) {  // loop over rows of second table
      if (tempProcIndex.find(i) !=
          tempProcIndex.end()) {  // ID changed because of addition to table
        if (tempProcIndex2.find(tempProcIndex.at(i)) !=
            tempProcIndex2.end()) {  // ID also changed because of removal
          newProcIndexB_p[i] = tempProcIndex2.at(tempProcIndex.at(i));
        } else {  // ID only changed because of addition to the table
          newProcIndexB_p[i] = tempProcIndex.at(i);
        }
      }
    }
    if (rowsToBeRemoved.size() > 0) {  // actually remove the rows
      Vector<rownr_t> rowsTBR(rowsToBeRemoved);
      proc.removeRow(rowsTBR);
    }
    os << "Added " << proc.nrow() - originalNrow << " rows and matched " << rowsToBeRemoved.size()
       << " rows in the processor subtable." << LogIO::POST;

  } else {
    // create map for second table only
    for (unsigned int i = 0; i < otherProc.nrow(); i++) {  // loop over rows of second table
      if (tempProcIndex.find(i) !=
          tempProcIndex.end()) {  // ID changed because of addition to table
        newProcIndexB_p[i] = tempProcIndex.at(i);
      }
    }
    os << "Added " << proc.nrow() - originalNrow << " rows in the processor subtable."
       << LogIO::POST;
  }  // end if(remRedunProcId)

  return proc.nrow();
}

Block<unsigned int> MSConcat::copyAntennaAndFeed(const MSAntenna& otherAnt,
                                                 const MSFeed& otherFeed) {
  // uses newSPWIndex_p; to be called after copySpwAndPol

  LogIO os(LogOrigin("MSConcat", "copyAntennaAndFeed"));

  const unsigned int nAntIds = otherAnt.nrow();
  Block<unsigned int> antMap(nAntIds);

  const MSAntennaColumns otherAntCols(otherAnt);
  MSAntennaColumns& antCols = antenna();
  MSAntenna& ant = itsMS.antenna();
  const Quantum<double> tol(1, "m");
  const ROTableRow otherAntRow(otherAnt);
  TableRow antRow(ant);
  TableRecord antRecord;
  // RecordFieldId nameAnt(MSAntenna::columnName(MSAntenna::NAME));

  MSFeedColumns& feedCols = feed();
  const MSFeedColumns otherFeedCols(otherFeed);

  const std::string& antIndxName = MSFeed::columnName(MSFeed::ANTENNA_ID);
  const std::string& spwIndxName = MSFeed::columnName(MSFeed::SPECTRAL_WINDOW_ID);
  MSFeed& feed = itsMS.feed();
  const ROTableRow otherFeedRow(otherFeed);
  TableRow feedRow(feed);
  TableRecord feedRecord, feedRecord2;
  ColumnsIndex feedIndex(otherFeed, Vector<std::string>(1, antIndxName));
  ColumnsIndex itsFeedIndex(feed, Vector<std::string>(1, antIndxName));

  RecordFieldPtr<int> antInd(feedIndex.accessKey(), antIndxName);
  RecordFieldPtr<int> itsAntInd(itsFeedIndex.accessKey(), antIndxName);

  RecordFieldId antField(antIndxName);
  RecordFieldId spwField(spwIndxName);

  if (!feedCols.focusLengthQuant().isNull() && otherFeedCols.focusLengthQuant().isNull()) {
    os << LogIO::WARN
       << "MS appended to has optional column FOCUS_LENGTH in FEED table, but MS to be appended "
          "does not.\n"
       << "Potential new rows in FEED will have FOCUS_LENGTH zero." << LogIO::POST;
  } else if (feedCols.focusLengthQuant().isNull() && !otherFeedCols.focusLengthQuant().isNull()) {
    os << LogIO::WARN
       << "MS appended to does not have optional column FOCUS_LENGTH in FEED table, but MS to be "
          "appended does.\n"
       << "Output FEED table will not have a FOCUS_LENGTH column." << LogIO::POST;
  }

  for (unsigned int a = 0; a < nAntIds; a++) {
    const int newAntId = antCols.matchAntennaAndStation(
        otherAntCols.name()(a), otherAntCols.station()(a), otherAntCols.positionMeas()(a), tol);

    bool addNewEntry = true;

    if (newAntId >= 0) {
      // Check that the FEED table contains all the entries for
      // this antenna and that they are the same.

      *antInd = a;
      *itsAntInd = newAntId;
      const Vector<rownr_t> feedsToCompare = feedIndex.getRowNumbers();
      const Vector<rownr_t> itsFeedsToCompare = itsFeedIndex.getRowNumbers();
      const unsigned int nFeedsToCompare = feedsToCompare.nelements();
      unsigned int matchingFeeds = 0;
      RowNumbers ignoreRows;
      Unit s("s");
      Unit m("m");

      if (itsFeedsToCompare.nelements() == nFeedsToCompare) {
        // cout << "Antenna " << a << " same number of feeds: "<< nFeedsToCompare << std::endl;
        for (unsigned int f = 0; f < nFeedsToCompare; f++) {
          unsigned int k = feedsToCompare(f);
          Quantum<double> newTimeQ;
          Quantum<double> newIntervalQ;

          int newSPWId = otherFeedCols.spectralWindowId()(k);
          if (doSPW_p) {  // the SPW table was rearranged
            // cout << "modifiying spwid from " << newSPWId << " to " << newSPWIndex_p.at(newSPWId)
            // << std::endl;
            newSPWId = getMapValue(newSPWIndex_p, newSPWId);
          }
          Quantum<double> fLengthQ;
          if (!otherFeedCols.focusLengthQuant().isNull()) {
            fLengthQ = otherFeedCols.focusLengthQuant()(k);
          }
          const int matchingFeedRow = feedCols.matchFeed(
              newTimeQ, newIntervalQ, a, otherFeedCols.feedId()(k), newSPWId,
              otherFeedCols.timeQuant()(k), otherFeedCols.intervalQuant()(k),
              otherFeedCols.numReceptors()(k), otherFeedCols.beamOffsetQuant()(k),
              otherFeedCols.polarizationType()(k), otherFeedCols.polResponse()(k),
              otherFeedCols.positionQuant()(k), otherFeedCols.receptorAngleQuant()(k), ignoreRows,
              fLengthQ);
          if (matchingFeedRow >= 0) {
            // cout << "Antenna " << a << " found matching feed " << matchingFeedRow << std::endl;
            if (newTimeQ.getValue(s) != 0.) {  // need to adjust time information

              //  	      cout << "this " << feedCols.timeQuant()(matchingFeedRow).getValue(s)
              //  << " "
              //  	          <<  feedCols.intervalQuant()(matchingFeedRow).getValue(s) <<
              //  std::endl; 	      cout << " other " << otherFeedCols.timeQuant()(k).getValue(s)
              //  << " "
              //  	          << otherFeedCols.intervalQuant()(k).getValue(s)   << std::endl;
              //  	      cout << " new " << newTimeQ.getValue(s) << " " <<
              //  newIntervalQ.getValue(s) << std::endl;

              // modify matchingFeedRow
              feedCols.timeQuant().put(matchingFeedRow, newTimeQ);
              feedCols.intervalQuant().put(matchingFeedRow, newIntervalQ);
            }
            matchingFeeds++;
            ignoreRows.resize(matchingFeeds, true);
            ignoreRows(matchingFeeds - 1) = matchingFeedRow;
          }
        }
      }

      antMap[a] = newAntId;
      addNewEntry = false;

      if (matchingFeeds != nFeedsToCompare) {
        //  	cout << "Antenna " << a << " did not find all needed feeds "
        //  	     << matchingFeeds << "/" << nFeedsToCompare << std::endl;
        const Vector<rownr_t> feedsToCopy = feedIndex.getRowNumbers();
        const unsigned int nFeedsToCopy = feedsToCopy.nelements();
        rownr_t destRow = feed.nrow();
        for (unsigned int f = 0; f < nFeedsToCopy; f++) {
          bool present = false;
          for (unsigned int g = 0; g < matchingFeeds; g++) {
            if (feedsToCopy(f) == ignoreRows(g)) {
              present = true;
              break;
            }
          }
          if (!present) {
            feed.addRow(1);
            feedRecord = otherFeedRow.get(feedsToCopy(f));
            feedRecord.define(antField, static_cast<int>(antMap[a]));
            if (doSPW_p) {  // the SPW table was rearranged
              int newSPWId = otherFeedCols.spectralWindowId()(feedsToCopy(f));
              //  	      cout << "When writing new feed row: modifiying spwid from " <<
              //  newSPWId
              //  		   << " to " << newSPWIndex_p.at(newSPWId) << std::endl;
              feedRecord.define(spwField, getMapValue(newSPWIndex_p, newSPWId));
            }
            feedRow.putMatchingFields(destRow, feedRecord);
            destRow++;
          }
        }
        //	cout << "Added " << rCount << " rows to the Feed table." << std::endl;
      }
      //       else{
      // 	cout << "Antenna " << a << " found all matching feeds: " << matchingFeeds <<
      // std::endl;
      //       }
    }

    if (addNewEntry) {  // need to add a new entry in the ANTENNA subtable

      antMap[a] = ant.nrow();
      ant.addRow();
      antRecord = otherAntRow.get(a);

      // determine if the antenna was just moved
      int movedAntId = -1;
      if ((movedAntId = antCols.matchAntenna(otherAntCols.name()(a), otherAntCols.positionMeas()(a),
                                             Quantum<double>(100, "AU"))) >= 0) {
        os << "*** Antenna " << antCols.name()(movedAntId) << " (station "
           << antCols.station()(movedAntId) << ", ID " << movedAntId
           << ") has changed its position between MSs." << std::endl
           << "    Moved antenna is on station " << otherAntCols.station()(a)
           << " and will have ID " << antMap[a] << "." << LogIO::POST;
        // 	String newName = otherAntCols.name()(a)+"m";
        // 	Int secondMovedAntId = -1;
        // 	Int count = 1;
        // 	while((secondMovedAntId=antCols.matchAntenna(newName,
        // 						     otherAntCols.positionMeas()(a),
        // Quantum<Double>(100, "AU")))
        // 	      >= 0){ // append numbers starting at 2 until there is no match
        // 	  newName = newName+String::toString(++count);
        // 	  movedAntId = secondMovedAntId;
        // 	}
        // 	os << "Antenna " << antCols.name()(movedAntId)  << " (ID " << movedAntId << ") has
        // changed its position between MSs."
        // 	   << " Moved antenna will be named " << newName << " (ID " << antMap[a] << ")" <<
        // LogIO::POST; 	antRecord.define(nameAnt, newName); // append an "m" to the name to
        // make it unique
      }

      antRow.putMatchingFields(antMap[a], antRecord);

      // Copy all the feeds associated with the antenna into the feed
      // table. I'm assuming that they are not already there.
      *antInd = a;
      const Vector<rownr_t> feedsToCopy = feedIndex.getRowNumbers();
      const unsigned int nFeedsToCopy = feedsToCopy.nelements();
      rownr_t destRow = feed.nrow();
      feed.addRow(nFeedsToCopy);
      // cout << "antenna " << antMap[a] << ": copying " <<  nFeedsToCopy << " feeds." << std::endl;
      for (unsigned int f = 0; f < nFeedsToCopy; f++, destRow++) {
        feedRecord = otherFeedRow.get(feedsToCopy(f));
        feedRecord.define(antField, static_cast<int>(antMap[a]));
        int newSPWId = otherFeedCols.spectralWindowId()(feedsToCopy(f));
        if (doSPW_p) {  // the SPW table was rearranged
          // cout << "modifiying spwid from " << newSPWId << " to " << newSPWIndex_p.at(newSPWId) <<
          // std::endl;
          newSPWId = getMapValue(newSPWIndex_p, newSPWId);
          feedRecord.define(spwField, newSPWId);
        }
        feedRow.putMatchingFields(destRow, feedRecord);
      }
    }
  }
  return antMap;
}

Block<unsigned int> MSConcat::copyState(const MSState& otherState) {
  const unsigned int nStateIds = otherState.nrow();
  Block<unsigned int> stateMap(nStateIds);

  const MSStateColumns otherStateCols(otherState);
  MSStateColumns& stateCols = state();
  MSState& stateT = itsMS.state();
  const ROTableRow otherStateRow(otherState);
  TableRow stateRow(stateT);
  const Quantum<double> tol(1, "K");

  for (unsigned int s = 0; s < nStateIds; s++) {
    const int newStateId = stateCols.matchState(
        otherStateCols.calQuant()(s), otherStateCols.loadQuant()(s), otherStateCols.obsMode()(s),
        otherStateCols.ref()(s), otherStateCols.sig()(s), otherStateCols.subScan()(s), tol);
    if (newStateId >= 0) {
      stateMap[s] = newStateId;
    } else {  // need to add a new entry in the STATE subtable
      stateMap[s] = stateT.nrow();
      stateT.addRow();
      stateRow.putMatchingFields(stateMap[s], otherStateRow.get(s));
    }
  }
  return stateMap;
}

Block<unsigned int> MSConcat::copyField(const MeasurementSet& otherms) {
  const MSField otherFld = otherms.field();
  const rownr_t nFlds = otherFld.nrow();
  Block<unsigned int> fldMap(nFlds);
  const Quantum<double> tolerance = itsDirTol;
  const MSFieldColumns otherFieldCols(otherFld);
  MSFieldColumns& fieldCols = field();

  const MDirection::Types dirType =
      MDirection::castType(fieldCols.referenceDirMeasCol().getMeasRef().getType());
  const MDirection::Types otherDirType =
      MDirection::castType(otherFieldCols.referenceDirMeasCol().getMeasRef().getType());

  MDirection::Convert dirCtr;
  if (dirType != otherDirType) {  // setup a converter
    dirCtr = MDirection::Convert(otherDirType, dirType);
  }
  MDirection refDir, delayDir, phaseDir;
  MSField& fld = itsMS.field();
  const ROTableRow otherFldRow(otherFld);
  RecordFieldId sourceIdId(MSSource::columnName(MSSource::SOURCE_ID));

  // find max ephemeris id
  int maxThisEphId = -2;  // meaning there is no EPHEMERIS_ID column in the field table
  Vector<double> validityRange;

  if (itsMS.field().actualTableDesc().isColumn(MSField::columnName(MSField::EPHEMERIS_ID))) {
    for (rownr_t i = 0; i < fieldCols.nrow(); i++) {
      if (fieldCols.ephemerisId()(i) > maxThisEphId) {
        maxThisEphId = fieldCols.ephemerisId()(i);
      }
    }
  }
  if (maxThisEphId >
      -1) {  // this MS has at least one field using an ephemeris.
             // maxThisEphId==-1 would mean there is an EPHEMERIS_ID column but there are no entries
    // find first and last obs time of other MS
    RowNumbers sortedI(otherms.nrow());
    MSMainColumns msmc(otherms);
    Vector<double> mainTimesV = msmc.time().getColumn();
    GenSortIndirect<double, rownr_t>::sort(sortedI, mainTimesV);
    validityRange.resize(2);
    validityRange(0) = mainTimesV(sortedI(0));
    validityRange(1) = mainTimesV(sortedI(otherms.nrow() - 1));
  }

  TableRow fldRow(fld);
  for (unsigned int f = 0; f < nFlds; f++) {
    std::string ephPath = otherFieldCols.ephemPath(f);
    double otherOrigTime = otherFieldCols.time()(f);

    try {
      delayDir = otherFieldCols.delayDirMeas(f);
      phaseDir = otherFieldCols.phaseDirMeas(f);
      refDir = otherFieldCols.referenceDirMeas(f);
    } catch (std::exception& x) {
      if (!ephPath.empty()) {
        LogIO os(LogOrigin("MSConcat", "copyField"));
        os << LogIO::SEVERE << "Field " << f << " (" << otherFieldCols.name()(f)
           << ", to be appended)"
           << " is using an ephemeris with incorrect time origin setup: the time origin ("
           << otherOrigTime
           << " s) in the FIELD table is outside the validity range of the ephemeris."
           << LogIO::POST;
      }
      throw(x);
    }

    if (dirType != otherDirType) {
      delayDir = dirCtr(delayDir.getValue());
      phaseDir = dirCtr(phaseDir.getValue());
      refDir = dirCtr(refDir.getValue());
    }

    // Attempt to preserve field names by looking up the field by name
    // and passing it as a hint when searching for fields with
    // matching directions below.
    int64_t tryRow = fieldCols.nrow() - 1;
    while (tryRow >= 0) {
      if (fieldCols.name()(tryRow) == otherFieldCols.name()(f)) break;
      tryRow--;
    }

    const int newFld =
        fieldCols.matchDirection(refDir, delayDir, phaseDir, tolerance, tryRow,
                                 otherOrigTime);  // compare at the start time of the other field
    // cout << "other field, newFld " << f << ", " << newFld << std::endl;

    bool canUseThisEntry = (newFld >= 0);
    if (canUseThisEntry) {
      std::string thisEphPath = fieldCols.ephemPath(newFld);
      if (!thisEphPath.empty()) {  // this field uses an ephemeris
        if (ephPath.empty()) {     // the other field does not
          canUseThisEntry = false;
        } else {  // both use an ephemeris
          // is the time coverage of this ephem sufficient to be also used for the other field?
          std::stringstream ss;
          for (unsigned int i = 0; i < 2; i++) {
            try {
              MDirection tMDir = fieldCols.phaseDirMeas(newFld, validityRange(i));
            } catch (std::exception& x) {
              canUseThisEntry = false;
              ss << validityRange(i) << ", ";
            }
          }
          if (!canUseThisEntry) {
            LogIO os(LogOrigin("MSConcat", "copyField"));
            os << LogIO::NORMAL << "Ephemeris " << thisEphPath << std::endl
               << " from field " << newFld << " (" << fieldCols.name()(newFld) << ") "
               << " cannot be used for data from field " << f << " (" << otherFieldCols.name()(f)
               << ", to be appended)"
               << " because it does not cover time(s) " << ss.str() << std::endl
               << " creating separate FIELD table entry." << LogIO::POST;
          }
        }
      } else {                   // this field does not use an ephemeris
        if (!ephPath.empty()) {  // the other field does
          canUseThisEntry = false;
        }
      }
    }

    if (canUseThisEntry &&
        (!itsRespectForFieldName ||
         (itsRespectForFieldName && fieldCols.name()(newFld) == otherFieldCols.name()(f)))) {
      fldMap[f] = newFld;
    } else {  // need to add a new entry in the FIELD subtable
      fldMap[f] = fld.nrow();
      fld.addRow();
      fldRow.putMatchingFields(fldMap[f], otherFldRow.get(f));

      if (dirType != otherDirType) {
        DebugAssert(fieldCols.numPoly()(fldMap[f]) == 0, AipsError);
        Vector<MDirection> vdir(1, refDir);
        fieldCols.referenceDirMeasCol().put(fldMap[f], vdir);
        vdir(0) = delayDir;
        fieldCols.delayDirMeasCol().put(fldMap[f], vdir);
        vdir(0) = phaseDir;
        fieldCols.phaseDirMeasCol().put(fldMap[f], vdir);
      }

      if (!ephPath.empty() &&
          otherFieldCols.ephemerisId()(f) > -1) {  // f has a non-trivial ephemeris id
        maxThisEphId++;
        std::string ephName = Path(ephPath).baseName();
        if (!fld.addEphemeris(
                maxThisEphId, ephPath,
                ephName.substr(ephName.find("_") + 1, ephName.size() - 4 - ephName.find("_") -
                                                          1))  // extract comment from name
        ) {
          LogIO os(LogOrigin("MSConcat", "copyField"));
          os << LogIO::SEVERE << "Error transferring ephemeris " << ephPath << " to concatvis."
             << LogIO::POST;
        }
        fieldCols.ephemerisId().put(fldMap[f], maxThisEphId);
      } else if (maxThisEphId > -2) {  // this MS has an ephemeris id column
        // for the case the appended MS has no ephemeris column, need to set the default explicitly
        fieldCols.ephemerisId().put(fldMap[f], -1);
      }

      // source table has been concatenated; use new index reference
      if (doSource_p) {
        int oldIndex = fieldCols.sourceId()(fldMap[f]);
        if (newSourceIndex_p.find(oldIndex) != newSourceIndex_p.end()) {
          fieldCols.sourceId().put(fldMap[f], newSourceIndex_p.at(oldIndex));
        }
      }
      if (doSource2_p) {
        int oldIndex = fieldCols.sourceId()(fldMap[f]);
        if (newSourceIndex2_p.find(oldIndex) != newSourceIndex2_p.end()) {
          fieldCols.sourceId().put(fldMap[f], newSourceIndex2_p.at(oldIndex));
        }
      }
    }
  }
  return fldMap;
}

bool MSConcat::copySource(const MeasurementSet& otherms) {
  doSource_p = false;
  if (Table::isReadable(itsMS.sourceTableName())) {
    MSSource& newSource = itsMS.source();
    MSSourceColumns& sourceCol = source();
    int maxSrcId = 0;
    if (!Table::isReadable(otherms.sourceTableName())) {
      return false;
    }
    const MSSource& otherSource = otherms.source();
    if (otherSource.nrow() == 0) {
      return false;
    }
    if (newSource.nrow() == 0) {
      maxSrcId = -1;
      // cout << "Initial source table is empty." << std::endl;
    } else {
      maxSrcId = max(sourceCol.sourceId().getColumn());
    }

    TableRecord sourceRecord;
    newSourceIndex_p.clear();
    int numrows = otherSource.nrow();
    int destRow = newSource.nrow();
    MSSourceColumns otherSourceCol(otherms.source());
    Vector<int> otherId = otherSourceCol.sourceId().getColumn();
    newSource.addRow(numrows);
    const ROTableRow otherSourceRow(otherSource);
    TableRow sourceRow(newSource);
    RecordFieldId sourceIdId(MSSource::columnName(MSSource::SOURCE_ID));
    RecordFieldId spwIdId(MSSource::columnName(MSSource::SPECTRAL_WINDOW_ID));
    // the spw ids
    Vector<int> otherSpectralWindowId = otherSourceCol.spectralWindowId().getColumn();

    for (int k = 0; k < numrows; ++k) {
      sourceRecord = otherSourceRow.get(k);
      // define a new source id
      newSourceIndex_p[k] = maxSrcId + 1 + otherId(k);
      sourceRecord.define(sourceIdId, maxSrcId + 1 + otherId(k));

      // define a new temporary spw id by subtracting 10000
      //  later to be replaced in updateSource
      if (otherSpectralWindowId(k) >= 0) {
        sourceRecord.define(spwIdId, otherSpectralWindowId(k) - 10000);
      }

      sourceRow.putMatchingFields(destRow, sourceRecord);

      ++destRow;
    }

    doSource_p = true;

    solSystObjects_p.clear();

    const MSFieldColumns otherFieldCols(otherms.field());
    const MSFieldColumns fieldCols(itsMS.field());
    for (rownr_t i = 0; i < itsMS.field().nrow(); i++) {
      MDirection::Types refType =
          MDirection::castType(fieldCols.phaseDirMeas(i).getRef().getType());
      if (refType >= MDirection::MERCURY &&
          refType < MDirection::N_Planets) {  // we have a solar system object
        solSystObjects_p[fieldCols.sourceId()(i)] = (int)refType;
      }
      if (!fieldCols.ephemPath(i).empty()) {             // this is an ephemeris object
        solSystObjects_p[fieldCols.sourceId()(i)] = -2;  // mark as -2
      }
    }
    for (rownr_t i = 0; i < otherms.field().nrow(); i++) {
      MDirection::Types refType =
          MDirection::castType(otherFieldCols.phaseDirMeas(i).getRef().getType());
      if (refType >= MDirection::MERCURY &&
          refType < MDirection::N_Planets) {  // we have a solar system object
        solSystObjects_p[otherFieldCols.sourceId()(i) + maxSrcId + 1] = (int)refType;
      }
      if (!otherFieldCols.ephemPath(i).empty()) {  // this is an ephemeris object
        solSystObjects_p[otherFieldCols.sourceId()(i) + maxSrcId + 1] = -2;  // mark as -2
      }
    }
  }

  return doSource_p;
}

bool MSConcat::updateSource() {  // to be called after copySource and copySpwAndPol
                                 //   but before copyField!

  doSource2_p = false;

  if (Table::isReadable(itsMS.sourceTableName())) {
    MSSource& newSource = itsMS.source();
    MSSourceColumns& sourceCol = source();

    // the number of rows in the source table
    int numrows_this = newSource.nrow();

    if (numrows_this > 0) {  // the source table is not empty

      TableRecord sourceRecord;

      // maps for recording the changes in source id
      std::map<int, int> tempSourceIndex;
      std::map<int, int> tempSourceIndex2;
      std::map<int, int> tempSourceIndex3;
      tempSourceIndex.clear();
      tempSourceIndex2.clear();
      tempSourceIndex3.clear();
      newSourceIndex2_p.clear();

      // the source columns
      Vector<int> thisId = sourceCol.sourceId().getColumn();
      Vector<int> thisSPWId = sourceCol.spectralWindowId().getColumn();

      // containers for the rows from the two input tables
      TableRow sourceRow(newSource);

      // convert the string containing the column name into a record field ID
      RecordFieldId sourceIdId(MSSource::columnName(MSSource::SOURCE_ID));
      RecordFieldId sourceSPWId(MSSource::columnName(MSSource::SPECTRAL_WINDOW_ID));

      // loop over the rows of the merged source table
      for (int j = 0; j < numrows_this; ++j) {
        if (thisSPWId(j) < -1) {  // came from the second input table
          sourceRecord = sourceRow.get(j);
          if (doSPW_p || newSPWIndex_p.find(thisSPWId(j) + 10000) !=
                             newSPWIndex_p.end()) {  // the SPW table was rearranged
            sourceCol.spectralWindowId().put(j, getMapValue(newSPWIndex_p, thisSPWId(j) + 10000));
            // sourceRecord.define(sourceSPWId, newSPWIndex_p.at(thisSPWId(j)+10000) );
          } else {  // the SPW table did not have to be rearranged, just revert changes to SPW from
                    // copySource
            sourceCol.spectralWindowId().put(j, thisSPWId(j) + 10000);
            // sourceRecord.define(sourceSPWId, thisSPWId(j)+10000 );
          }
          // sourceRow.putMatchingFields(j, sourceRecord);
        }  // end for j
      }

      // Check if there are redundant rows and remove them creating map for copyField
      // loop over the columns of the merged source table
      Vector<bool> rowToBeRemoved(numrows_this, false);
      vector<rownr_t> rowsToBeRemoved;
      Vector<int> thisSPWIdB = sourceCol.spectralWindowId().getColumn();

      for (int j = 0; j < numrows_this; ++j) {
        if (rowToBeRemoved(j)) {
          continue;
        }
        // check if row j has an equivalent row somewhere else in the table
        int reftypej = getMapValue(solSystObjects_p, thisId(j));
        for (int k = j + 1; k < numrows_this; ++k) {
          if (!rowToBeRemoved(k)) {
            if (thisSPWIdB(j) == thisSPWIdB(k)) {  // the SPW id is the same
              int reftypek = getMapValue(solSystObjects_p, thisId(k));
              bool sameSolSystObjects =
                  ((reftypek == reftypej) && (reftypek > -1))  // object with solar syst ref frame
                  || ((reftypek == reftypej) && (reftypek == -2));  // ephemeris object
              if (sourceRowsEquivalent(
                      sourceCol, j, k,
                      sameSolSystObjects)) {  // and all columns are the same (not testing source,
                                              // spw id, time, and interval)
                // cout << "Found SOURCE rows " << j << " and " << k << " to be identical." <<
                // std::endl;

                // set the time and interval to a superset of the two
                double blowk = sourceCol.time()(k) - sourceCol.interval()(k) / 2.;
                double bhighk = sourceCol.time()(k) + sourceCol.interval()(k) / 2.;
                double blowj = sourceCol.time()(j) - sourceCol.interval()(j) / 2.;
                double bhighj = sourceCol.time()(j) + sourceCol.interval()(j) / 2.;
                double newInterval = max(bhighk, bhighj) - min(blowk, blowj);
                double newTime = (max(bhighk, bhighj) + min(blowk, blowj)) / 2.;

                // cout << "new time = " << newTime << ", new interval = " << newInterval <<
                // std::endl;

                sourceCol.interval().put(j, newTime);
                sourceCol.interval().put(k, newTime);
                sourceCol.interval().put(j, newInterval);
                sourceCol.interval().put(k, newInterval);

                // make entry in map for (k, j) and delete k
                tempSourceIndex[thisId(k)] = thisId(j);
                rowToBeRemoved(k) = true;
                rowsToBeRemoved.push_back(k);
              }
            }
          }
        }
      }  // end for j

      int newNumrows_this = numrows_this;  // copy of number of rows
      Vector<int> newThisId(thisId);       // copy of vector of IDs

      if (rowsToBeRemoved.size() > 0) {  // actually remove the rows
        Vector<rownr_t> rowsTBR(rowsToBeRemoved);
        newSource.removeRow(rowsTBR);
        //	cout << "Removed " << rowsToBeRemoved.size() << " redundant rows from SOURCE table."
        //<< std::endl;
        newNumrows_this = newSource.nrow();               // update number of rows
        sourceCol.sourceId().getColumn(newThisId, true);  // update vector if IDs
      }

      // renumber consecutively
      int nnrow = 0;
      for (int j = 0; j < newNumrows_this; ++j) {
        if (newThisId(j) > nnrow) {
          nnrow++;
          // sourceRecord = sourceRow.get(j);
          // sourceRecord.define(sourceIdId, nnrow );
          // sourceRow.putMatchingFields(j, sourceRecord);
          tempSourceIndex2[newThisId(j)] = nnrow;
          sourceCol.sourceId().put(j, nnrow);
        }
      }

      // give equivalent rows the same source id
      bool rowsRenamed(false);
      int nDistinctSources = newNumrows_this;
      Vector<int> thisSourceId = sourceCol.sourceId().getColumn();
      for (int j = 0; j < newNumrows_this; ++j) {
        // check if row j has an equivalent row somewhere down in the table
        int reftypej = getMapValue(solSystObjects_p, thisId(j));
        for (int k = j + 1; k < newNumrows_this; ++k) {
          if (thisSourceId(j) != thisSourceId(k)) {
            int reftypek = getMapValue(solSystObjects_p, thisId(k));
            bool sameSolSystObjects =
                ((reftypek == reftypej) && (reftypek > -1))  // object with solar syst ref frame
                || ((reftypek == reftypej) && (reftypek == -2));  // ephemeris object;
            if (sourceRowsEquivalent(sourceCol, j, k, sameSolSystObjects)) {
              // all columns are the same except source id (not testing spw id),
              // spw id must be different, otherwise row would have been deleted above
              // cout << "Found SOURCE rows " << j << " and " << k << " to be identical except for
              // the SPW ID and source id. "
              //	 << newThisId(k) << " mapped to " << newThisId(j) << std::endl;
              //  give same source id
              //  make entry in map for (k, j) and rename k
              tempSourceIndex3[newThisId(k)] = newThisId(j);
              // sourceRecord = sourceRow.get(k);
              // sourceRecord.define(sourceIdId, newThisId(j) );
              // sourceRow.putMatchingFields(k, sourceRecord);
              thisSourceId(k) = newThisId(j);
              rowsRenamed = true;
              nDistinctSources--;
            }
          }
        }
      }  // end for j
      if (rowsRenamed) {
        sourceCol.sourceId().putColumn(thisSourceId);
      }

      //      cout << "Ndistinct = " << nDistinctSources << std::endl;

      if (rowsRenamed) {                                  // reduce ID values to minimal range
        sourceCol.sourceId().getColumn(newThisId, true);  // update vector if IDs
        int counter = 0;
        for (int j = 0; j < newNumrows_this; ++j) {
          if (newThisId(j) >= nDistinctSources) {
            sourceRecord = sourceRow.get(j);
            tempSourceIndex3[newThisId(j)] = nDistinctSources - counter - 1;
            sourceRecord.define(sourceIdId, nDistinctSources - counter - 1);
            sourceRow.putMatchingFields(j, sourceRecord);
            counter++;
            // 	    cout << "Found SOURCE row " << j << " to have a source id " << newThisId(j)
            //               << " larger than the number of distinct sources: " << nDistinctSources
            //               << ". "
            // 		 << newThisId(j) << " mapped to " << nDistinctSources-counter-1 <<
            // std::endl;
          }
        }
      }

      if (rowsToBeRemoved.size() > 0 || rowsRenamed) {
        // create map for copyField
        for (int j = 0; j < numrows_this; ++j) {  // loop over old indices
          if (tempSourceIndex.find(j) !=
              tempSourceIndex.end()) {  // ID changed because of redundancy
            if (tempSourceIndex2.find(tempSourceIndex.at(j)) !=
                tempSourceIndex2.end()) {  // ID changed also because of renumbering
              if (tempSourceIndex3.find(tempSourceIndex2.at(tempSourceIndex.at(j))) !=
                  tempSourceIndex3.end()) {  // ID also changed because of renaming
                newSourceIndex2_p[j] =
                    tempSourceIndex3.at(tempSourceIndex2.at(tempSourceIndex.at(j)));  // abc
              } else {  // ID changed because of redundancy and renumberning
                newSourceIndex2_p[j] = tempSourceIndex2.at(tempSourceIndex.at(j));  // ab
              }
            } else {
              if (tempSourceIndex3.find(tempSourceIndex.at(j)) !=
                  tempSourceIndex3.end()) {  // ID  changed because of redundancy and renaming
                newSourceIndex2_p[j] = tempSourceIndex3.at(tempSourceIndex.at(j));  // ac
              } else {  // ID only changed because of redundancy
                newSourceIndex2_p[j] = tempSourceIndex.at(j);  // a
              }
            }
          } else if (tempSourceIndex2.find(j) != tempSourceIndex2.end()) {
            if (tempSourceIndex3.find(tempSourceIndex2.at(j)) !=
                tempSourceIndex3.end()) {  // ID  changed because of renumbering and renaming
              newSourceIndex2_p[j] = tempSourceIndex3.at(tempSourceIndex2.at(j));  // bc
            } else {  // ID only changed because of renumbering
              newSourceIndex2_p[j] = tempSourceIndex2.at(j);  // b
            }
          } else if (tempSourceIndex3.find(j) !=
                     tempSourceIndex3.end()) {              // ID only changed because of renaming
            newSourceIndex2_p[j] = tempSourceIndex3.at(j);  // c
          }
        }
        doSource2_p = true;
      }

    }  // end if(numrows_this > 0)
  }
  return doSource2_p;
}

bool MSConcat::updateSource2() {  // to be called after copyField

  // Go over the SOURCE table in the light of FIELD table merging
  // and correct SOURCE IDs if necessary.

  bool rval = false;  // were changes made?

  if (Table::isReadable(itsMS.sourceTableName())) {
    MSSource& newSource = itsMS.source();
    MSSourceColumns& sourceCol = source();
    MSFieldColumns& fieldCol = field();
    vector<rownr_t> rowsToBeRemoved;

    // the number of rows in the source table
    int numrows_this = newSource.nrow();

    if (numrows_this > 0) {  // the source table is not empty

      Vector<int> thisId = sourceCol.sourceId().getColumn();
      Vector<std::string> thisName = sourceCol.name().getColumn();
      Vector<int> thisSPWId = sourceCol.spectralWindowId().getColumn();
      Vector<int> thisFSId = fieldCol.sourceId().getColumn();

      // loop over the rows of the merged source table
      for (int j = 0; j < numrows_this; ++j) {
        if (std::find(thisFSId.begin(), thisFSId.end(), thisId[j]) ==
            thisFSId.end()) {  // source id doesn't exist in field table
          // cout << "source id " <<   thisId[j] << " doesn't exist in field table" << std::endl;
          //  find equivalent source with different SPW and take that ID
          int foundRow = -1;
          for (int k = 0; k < numrows_this; ++k) {
            if (thisSPWId[k] != thisSPWId[j] && thisId[k] != thisId[j] &&
                sourceRowsEquivalent(sourceCol, k, j, false,
                                     true)) {  // do check direction but not transition and rest
                                               // (they are potentially different for each SPW)
              foundRow = k;
              break;
            }
          }
          if (foundRow >= 0) {
            sourceCol.sourceId().put(j, thisId[foundRow]);
            thisId[j] = thisId[foundRow];
          } else {  // no adequate source id found
            // cout << "Selecting row " << j << " for removal from SOURCE table." << std::endl;
            rowsToBeRemoved.push_back(j);
          }
          rval = true;
        }
      }

      if (rowsToBeRemoved.size() > 0) {  // actually remove the rows
        Vector<rownr_t> rowsTBR(rowsToBeRemoved);
        newSource.removeRow(rowsTBR);
        // cout << "Removed " << rowsToBeRemoved.size() << " stray rows from SOURCE table." <<
        // std::endl;
      }
    }
  }
  return rval;
}

bool MSConcat::sourceRowsEquivalent(const MSSourceColumns& sourceCol, const rownr_t& rowi,
                                    const rownr_t& rowj, const bool dontTestDirection,
                                    const bool dontTestTransAndRest) {
  // check if the two SOURCE table rows are identical IGNORING SOURCE_ID, SPW_ID, time, and interval

  bool areEquivalent(false);

  // test the non-optional columns first
  if (areEQ(sourceCol.calibrationGroup(), rowi, rowj) && areEQ(sourceCol.code(), rowi, rowj) &&
      areEQ(sourceCol.name(), rowi, rowj) && areEQ(sourceCol.numLines(), rowi, rowj) &&
      // do NOT test SPW ID!
      // areEQ(sourceCol.spectralWindowId(), rowi, rowj) &&
      (areEQ(sourceCol.direction(), rowi, rowj) || dontTestDirection) &&
      areEQ(sourceCol.properMotion(), rowi, rowj)) {
    //    cout << "All non-optionals equal" << std::endl;

    // test the optional columns next
    areEquivalent = true;
    if (!(sourceCol.position().isNull()) && !dontTestDirection) {
      try {
        areEquivalent = areEQ(sourceCol.position(), rowi, rowj);
      } catch (std::exception& x) {
        // row has invalid data
        areEquivalent = true;
      }
      //      if(!areEquivalent) cout << "not equal position" << std::endl;
    }
    if (!(sourceCol.pulsarId().isNull())) {
      try {
        areEquivalent = areEQ(sourceCol.pulsarId(), rowi, rowj);
      } catch (std::exception& x) {
        // row has invalid data
        areEquivalent = true;
      }
      //      if(!areEquivalent) cout << "not equal pulsarId" << std::endl;
    }
    if (!dontTestTransAndRest && !(sourceCol.restFrequency().isNull())) {
      try {
        areEquivalent = areEQ(sourceCol.restFrequency(), rowi, rowj);
      } catch (std::exception& x) {
        // row has invalid data
        areEquivalent = true;
      }
      //      if(!areEquivalent) cout << "not equal restFrequency" << std::endl;
    }
    if (!(sourceCol.sysvel().isNull())) {
      try {
        areEquivalent = areEQ(sourceCol.sysvel(), rowi, rowj);
      } catch (std::exception& x) {
        // row has invalid data
        areEquivalent = true;
      }
      //      if(!areEquivalent) cout << "not equal sysvel" << std::endl;
    }
    if (!dontTestTransAndRest && !(sourceCol.transition().isNull())) {
      try {
        areEquivalent = areEQ(sourceCol.transition(), rowi, rowj);
      } catch (std::exception& x) {
        // row has invalid data
        areEquivalent = true;
      }
      //      if(!areEquivalent) cout << "not equal transition" << std::endl;
    }
  }
  return areEquivalent;
}

bool MSConcat::obsRowsEquivalent(const MSObservationColumns& obsCol, const rownr_t& rowi,
                                 const rownr_t& rowj) {
  // check if the two OBSERVATION table rows are identical ignoring LOG and SCHEDULE

  bool areEquivalent(false);

  if (areEQ(obsCol.flagRow(), rowi, rowj) && areEQ(obsCol.observer(), rowi, rowj) &&
      areEQ(obsCol.project(), rowi, rowj) && areEQ(obsCol.releaseDate(), rowi, rowj) &&
      areEQ(obsCol.telescopeName(), rowi, rowj) && areEQ(obsCol.timeRange(), rowi, rowj)) {
    areEquivalent = true;
  }
  return areEquivalent;
}

bool MSConcat::procRowsEquivalent(const MSProcessorColumns& procCol, const unsigned int& rowi,
                                  const unsigned int& rowj) {
  // check if the two PROCESSOR table rows are identical

  bool areEquivalent(false);

  if (areEQ(procCol.flagRow(), rowi, rowj) && areEQ(procCol.modeId(), rowi, rowj) &&
      areEQ(procCol.type(), rowi, rowj) && areEQ(procCol.typeId(), rowi, rowj) &&
      areEQ(procCol.subType(), rowi, rowj)) {
    areEquivalent = true;

    // passId is optional
    if (!procCol.passId().isNull() && !areEQ(procCol.passId(), rowi, rowj)) {
      areEquivalent = false;
    }
  }
  return areEquivalent;
}

Block<unsigned int> MSConcat::copySpwAndPol(const MSSpectralWindow& otherSpw,
                                            const MSPolarization& otherPol,
                                            const MSDataDescription& otherDD) {
  LogIO os(LogOrigin("MSConcat", "copySpwAndPol"));

  const unsigned int nDDs = otherDD.nrow();
  Block<unsigned int> ddMap(nDDs);

  const MSSpWindowColumns otherSpwCols(otherSpw);
  MSSpectralWindow& spw = itsMS.spectralWindow();
  MSSpWindowColumns& spwCols = spectralWindow();
  const ROTableRow otherSpwRow(otherSpw);
  TableRow spwRow(spw);
  const MSPolarizationColumns otherPolCols(otherPol);
  MSPolarization& pol = itsMS.polarization();
  MSPolarizationColumns& polCols = polarization();
  const ROTableRow otherPolRow(otherPol);
  TableRow polRow(pol);

  const MSDataDescColumns otherDDCols(otherDD);
  MSDataDescColumns& ddCols = dataDescription();

  const Quantum<double> freqTol = itsFreqTol;
  const std::string& spwIdxName = MSDataDescription::columnName(MSDataDescription::SPECTRAL_WINDOW_ID);
  const std::string& polIdxName = MSDataDescription::columnName(MSDataDescription::POLARIZATION_ID);
  Vector<std::string> ddIndexCols(2);
  ddIndexCols(0) = spwIdxName;
  ddIndexCols(1) = polIdxName;
  ColumnsIndex ddIndex(itsMS.dataDescription(), ddIndexCols);
  RecordFieldPtr<int> newSpwPtr(ddIndex.accessKey(), spwIdxName);
  RecordFieldPtr<int> newPolPtr(ddIndex.accessKey(), polIdxName);
  Vector<int> corrInt;
  Vector<Stokes::StokesTypes> corrPol;
  itsChanReversed.resize(nDDs);
  itsChanReversed.set(false);
  newSPWIndex_p.clear();
  doSPW_p = false;

  Vector<bool> foundInDD(otherSpw.nrow(), false);

  // loop over the rows of the other data description table
  for (unsigned int d = 0; d < nDDs; d++) {
    // cout << "other DD " << d << std::endl;
    bool matchedSPW = false;
    DebugAssert(otherDDCols.spectralWindowId()(d) >= 0 &&
                    otherDDCols.spectralWindowId()(d) < static_cast<int>(otherSpw.nrow()),
                AipsError);
    const int otherSpwId = otherDDCols.spectralWindowId()(d);
    DebugAssert(otherSpwCols.numChan()(otherSpwId) > 0, AipsError);

    foundInDD(otherSpwId) = true;

    Vector<double> otherFreqs = otherSpwCols.chanFreq()(otherSpwId);

    if (otherSpwCols.totalBandwidthQuant()(otherSpwId).getValue(Unit("Hz")) <= 0.) {
      os << LogIO::WARN << "Negative or zero total bandwidth in SPW " << otherSpwId
         << " of MS to be appended." << LogIO::POST;
    }

    *newSpwPtr = spwCols.matchSpw(otherSpwCols.refFrequencyMeas()(otherSpwId),
                                  static_cast<unsigned int>(otherSpwCols.numChan()(otherSpwId)),
                                  otherSpwCols.totalBandwidthQuant()(otherSpwId),
                                  otherSpwCols.ifConvChain()(otherSpwId), freqTol, otherFreqs,
                                  itsChanReversed[d]);

    if (*newSpwPtr < 0) {
      // cout << "no counterpart found for other spw " << otherSpwId << std::endl;
      // need to add a new entry in the SPECTRAL_WINDOW subtable
      *newSpwPtr = spw.nrow();
      spw.addRow();
      spwRow.putMatchingFields(*newSpwPtr, otherSpwRow.get(otherSpwId));
      // fill map to be used by updateSource()
      newSPWIndex_p[otherSpwId] = *newSpwPtr;
      // There cannot be an entry in the DATA_DESCRIPTION Table
      doSPW_p = true;
    } else {
      // cout << "counterpart found for other spw " << otherSpwId
      //     << " found in this spw " << *newSpwPtr << std::endl;
      matchedSPW = true;
      if (*newSpwPtr != otherSpwId) {
        newSPWIndex_p[otherSpwId] = *newSpwPtr;
      }
    }

    DebugAssert(otherDDCols.polarizationId()(d) >= 0 &&
                    otherDDCols.polarizationId()(d) < static_cast<int>(otherPol.nrow()),
                AipsError);
    const unsigned int otherPolId = static_cast<unsigned int>(otherDDCols.polarizationId()(d));

    otherPolCols.corrType().get(otherPolId, corrInt, true);
    const unsigned int nCorr = corrInt.nelements();
    corrPol.resize(nCorr);
    for (unsigned int p = 0; p < nCorr; p++) {
      corrPol(p) = Stokes::type(corrInt(p));
    }
    bool matchedDD = false;
    unsigned int numActPol = 0;
    while (numActPol < polCols.nrow()) {
      *newPolPtr = polCols.match(corrPol, numActPol);
      if (*newPolPtr < 0) {
        // cout << "need to add a new entry in the POLARIZATION subtable" << std::endl;
        *newPolPtr = pol.nrow();
        pol.addRow();
        polRow.putMatchingFields(*newPolPtr, otherPolRow.get(otherPolId));
        break;  // break out of the while loop
      } else {  // we have a Pol match
        if (matchedSPW) {
          // We need to check if there exists an entry in the DATA_DESCRIPTION
          // table with the required spectral window and polarization index.
          ddMap[d] = ddIndex.getRowNumber(
              matchedDD);  // sets matchedDD to true if a matching DD table entry is found
        }
        // cout << "Found matching pol. Fould matching DD? " << matchedDD << " d ddMap[d] " << d <<
        // " " << ddMap[d] << std::endl;
      }
      ++numActPol;
    }

    if (!matchedDD) {
      // Add an entry to the data description sub-table
      ddMap[d] = ddCols.nrow();
      itsMS.dataDescription().addRow(1);
      ddCols.polarizationId().put(ddMap[d], *newPolPtr);
      ddCols.spectralWindowId().put(ddMap[d], *newSpwPtr);
    }
  }

  // Finally, see if there are additional SPWs in the SPW table which are
  //  not used in the DD table
  for (unsigned int otherSpwId = 0; otherSpwId < otherSpw.nrow(); otherSpwId++) {
    if (!foundInDD(otherSpwId)) {  // not already processed above

      DebugAssert(otherSpwCols.numChan()(otherSpwId) > 0, AipsError);
      Vector<double> otherFreqs = otherSpwCols.chanFreq()(otherSpwId);

      if (otherSpwCols.totalBandwidthQuant()(otherSpwId).getValue(Unit("Hz")) <= 0.) {
        os << LogIO::WARN << "Negative or zero total bandwidth in SPW " << otherSpwId
           << " of MS to be appended." << LogIO::POST;
      }
      bool chanReversed = false;

      int newSpwId = spwCols.matchSpw(otherSpwCols.refFrequencyMeas()(otherSpwId),
                                      static_cast<unsigned int>(otherSpwCols.numChan()(otherSpwId)),
                                      otherSpwCols.totalBandwidthQuant()(otherSpwId),
                                      otherSpwCols.ifConvChain()(otherSpwId), freqTol, otherFreqs,
                                      chanReversed);

      if (newSpwId < 0) {
        // cout << "Second iteration: no counterpart found for other spw " << otherSpwId <<
        // std::endl; need to add a new entry in the SPECTRAL_WINDOW subtable
        newSpwId = spw.nrow();
        spw.addRow();
        spwRow.putMatchingFields(newSpwId, otherSpwRow.get(otherSpwId));
        // fill map to be used by updateSource()
        newSPWIndex_p[otherSpwId] = newSpwId;
        doSPW_p = true;
      }
      // else{
      // cout << "Second iteration: counterpart found for other spw " << otherSpwId
      //     << " found in this spw " << newSpwId << std::endl;
      //
      // }

    }  // endif
  }

  return ddMap;
}

void MSConcat::updateModelDataKeywords(MeasurementSet& theMS) {
  int nSpw = theMS.spectralWindow().nrow();
  MSSpWindowColumns msSpW(theMS.spectralWindow());
  Matrix<int> selection(2, nSpw);
  // fill in default selection
  selection.row(0) = 0;  // start
  selection.row(1) = msSpW.numChan().getColumn();
  TableColumn col(theMS, "MODEL_DATA");
  if (col.keywordSet().isDefined("CHANNEL_SELECTION"))
    col.rwKeywordSet().removeField("CHANNEL_SELECTION");
  col.rwKeywordSet().define("CHANNEL_SELECTION", selection);
}
// Local Variables:
// compile-command: "gmake MSConcat"
// End:

}  // namespace casacore
