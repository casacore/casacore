// # MSTableImpl.cc:  the class that hold measurements from telescopes
// # Copyright (C) 1995,1996,1997,1999,2000,2001,2002,2016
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

#include <casacore/ms/MeasurementSets/MSTableImpl.h>
#include <casacore/casa/BasicSL/String.h>
#include <casacore/tables/Tables/SetupNewTab.h>
#include <casacore/tables/Tables/TableDesc.h>
#include <casacore/tables/Tables/ColDescSet.h>
#include <casacore/tables/Tables/TableRecord.h>
#include <casacore/tables/Tables/ScaColDesc.h>
#include <casacore/tables/Tables/ScaRecordColDesc.h>
#include <casacore/tables/Tables/ArrColDesc.h>
#include <casacore/tables/DataMan/StManAipsIO.h>
#include <casacore/tables/DataMan/ForwardCol.h>
#include <casacore/tables/DataMan/CompressFloat.h>
#include <casacore/tables/DataMan/CompressComplex.h>
#include <casacore/casa/Arrays/ArrayLogical.h>
#include <casacore/casa/Arrays/Vector.h>
#include <casacore/casa/Utilities/Assert.h>
#include <casacore/casa/Exceptions/Error.h>

#include <casacore/measures/TableMeasures/TableMeasRefDesc.h>
#include <casacore/measures/TableMeasures/TableMeasValueDesc.h>
#include <casacore/measures/TableMeasures/TableMeasDesc.h>
#include <casacore/measures/TableMeasures/TableQuantumDesc.h>
#include <casacore/measures/Measures/MDirection.h>
#include <casacore/measures/Measures/MDoppler.h>
#include <casacore/measures/Measures/MEpoch.h>
#include <casacore/measures/Measures/MFrequency.h>
#include <casacore/measures/Measures/MPosition.h>
#include <casacore/measures/Measures/MRadialVelocity.h>
#include <casacore/measures/Measures/MBaseline.h>
#include <casacore/measures/Measures/Muvw.h>
#include <casacore/measures/Measures/MEarthMagnetic.h>

#include <casacore/casa/iostream.h>

#include <string>

namespace casacore {  // # NAMESPACE CASACORE - BEGIN

void MSTableImpl::addMeasColumn(TableDesc& td, const std::string& column,
                                const std::string& measure, const std::string& refCol) {
  std::string meas = measure;
  ToLowerCaseInPlace(meas);
  TableMeasRefDesc measRef;
  TableMeasValueDesc measVal(td, column);
  if (!refCol.empty()) measRef = TableMeasRefDesc(td, refCol);
  if (meas == "direction") {
    if (refCol.empty()) measRef = TableMeasRefDesc(MDirection::DEFAULT);
    TableMeasDesc<MDirection> measCol(measVal, measRef);
    measCol.write(td);
  } else if (meas == "doppler") {
    if (refCol.empty()) measRef = TableMeasRefDesc(MDoppler::DEFAULT);
    TableMeasDesc<MDoppler> measCol(measVal, measRef);
    measCol.write(td);
  } else if (meas == "epoch") {
    if (refCol.empty()) measRef = TableMeasRefDesc(MEpoch::DEFAULT);
    TableMeasDesc<MEpoch> measCol(measVal, measRef);
    measCol.write(td);
  } else if (meas == "frequency") {
    if (refCol.empty()) measRef = TableMeasRefDesc(MFrequency::DEFAULT);
    TableMeasDesc<MFrequency> measCol(measVal, measRef);
    measCol.write(td);
  } else if (meas == "position") {
    if (refCol.empty()) measRef = TableMeasRefDesc(MPosition::DEFAULT);
    TableMeasDesc<MPosition> measCol(measVal, measRef);
    measCol.write(td);
  } else if (meas == "radialvelocity") {
    if (refCol.empty()) measRef = TableMeasRefDesc(MRadialVelocity::DEFAULT);
    TableMeasDesc<MRadialVelocity> measCol(measVal, measRef);
    measCol.write(td);
  } else if (meas == "baseline") {
    if (refCol.empty()) measRef = TableMeasRefDesc(MBaseline::DEFAULT);
    TableMeasDesc<MBaseline> measCol(measVal, measRef);
    measCol.write(td);
  } else if (meas == "uvw") {
    if (refCol.empty()) measRef = TableMeasRefDesc(Muvw::DEFAULT);
    TableMeasDesc<Muvw> measCol(measVal, measRef);
    measCol.write(td);
  } else if (meas == "earthmagnetic") {
    if (refCol.empty()) measRef = TableMeasRefDesc(MEarthMagnetic::DEFAULT);
    TableMeasDesc<MEarthMagnetic> measCol(measVal, measRef);
    measCol.write(td);
  }
}

void MSTableImpl::addColumnToDesc(TableDesc& td, const std::string& colName, int colDType,
                                  const std::string& colComment, const std::string& colUnit,
                                  const std::string& colMeasure, int ndim, const IPosition& shape,
                                  int option, const std::string& refCol) {
  // if the column already exists, simply return
  // NOTE: this does NOT check for the correct type or number of dimensions
  if (td.isColumn(colName)) return;
  if ((colDType >= TpBool && colDType <= TpString) || colDType == TpRecord) {
    switch (colDType) {
      case TpBool:
        td.addColumn(ScalarColumnDesc<bool>(colName, colComment));
        break;
      case TpInt:
        td.addColumn(ScalarColumnDesc<int>(colName, colComment));
        break;
      case TpFloat:
        td.addColumn(ScalarColumnDesc<float>(colName, colComment));
        break;
      case TpDouble:
        td.addColumn(ScalarColumnDesc<double>(colName, colComment));
        // Check if this should be a TableMeasure column
        if (colMeasure == "Epoch" || colMeasure == "Frequency" || colMeasure == "Doppler") {
          // Epoch, Frequency and Doppler are scalar TableMeasures
          addMeasColumn(td, colName, colMeasure, refCol);
        }
        break;
      case TpComplex:
        td.addColumn(ScalarColumnDesc<Complex>(colName, colComment));
        break;
      case TpString:
        td.addColumn(ScalarColumnDesc<std::string>(colName, colComment));
        break;
      case TpRecord:
        // note we use TableRecord iso Record, there is no TpTableRecord
        td.addColumn(ScalarRecordColumnDesc(colName, colComment));
        break;
        /* these are not needed in the MS
                case TpChar:
                    td.addColumn(ScalarColumnDesc<char>(colName,colComment));
                    break;
                case TpUChar:
                    td.addColumn(ScalarColumnDesc<unsigned char>(colName,colComment));
                    break;
                case TpShort:
                    td.addColumn(ScalarColumnDesc<short>(colName,colComment));
                    break;
                case TpUShort:
                    td.addColumn(ScalarColumnDesc<unsigned short>(colName,colComment));
                    break;
                case TpUInt:
                    td.addColumn(ScalarColumnDesc<unsigned int>(colName,colComment));
                    break;
                case TpDComplex:
                    td.addColumn(ScalarColumnDesc<DComplex>(colName,colComment));
                    break;
        */
      default:
        break;
    }
  } else if (colDType >= TpArrayBool && colDType <= TpArrayString) {
    if (option == 0) {
      switch (colDType) {
        case TpArrayBool:
          td.addColumn(ArrayColumnDesc<bool>(colName, colComment, ndim));
          break;
        case TpArrayInt:
          td.addColumn(ArrayColumnDesc<int>(colName, colComment, ndim));
          break;
        case TpArrayFloat:
          td.addColumn(ArrayColumnDesc<float>(colName, colComment, ndim));
          break;
        case TpArrayDouble:
          td.addColumn(ArrayColumnDesc<double>(colName, colComment, ndim));
          // Check if this should be a TableMeasure column
          if (colMeasure != "") {
            addMeasColumn(td, colName, colMeasure, refCol);
          }
          break;
        case TpArrayComplex:
          td.addColumn(ArrayColumnDesc<Complex>(colName, colComment, ndim));
          break;
        case TpArrayString:
          td.addColumn(ArrayColumnDesc<std::string>(colName, colComment, ndim));
          break;
          /*
                      case TpArrayChar:
                          td.addColumn(ArrayColumnDesc<char>(colName,colComment,ndim));
                          break;
                      case TpArrayUChar:
                          td.addColumn(ArrayColumnDesc<unsigned char>(colName,colComment,ndim));
                          break;
                      case TpArrayShort:
                          td.addColumn(ArrayColumnDesc<short>(colName,colComment,ndim));
                          break;
                      case TpArrayUShort:
                          td.addColumn(ArrayColumnDesc<unsigned short>(colName,colComment,ndim));
                          break;
                      case TpArrayUInt:
                          td.addColumn(ArrayColumnDesc<unsigned int>(colName,colComment,ndim));
                          break;
                      case TpArrayDComplex:
                          td.addColumn(ArrayColumnDesc<DComplex>(colName,colComment,ndim));
                          break;
          */
        default:
          break;
      }
    } else {
      switch (colDType) {
        case TpArrayBool:
          td.addColumn(ArrayColumnDesc<bool>(colName, colComment, shape, option));
          break;
        case TpArrayInt:
          td.addColumn(ArrayColumnDesc<int>(colName, colComment, shape, option));
          break;
        case TpArrayFloat:
          td.addColumn(ArrayColumnDesc<float>(colName, colComment, shape, option));
          break;
        case TpArrayDouble:
          td.addColumn(ArrayColumnDesc<double>(colName, colComment, shape, option));
          // Check if this should be a TableMeasure column
          if (colMeasure != "") {
            addMeasColumn(td, colName, colMeasure, refCol);
          }
          break;
        case TpArrayComplex:
          td.addColumn(ArrayColumnDesc<Complex>(colName, colComment, shape, option));
          break;
        case TpArrayString:
          td.addColumn(ArrayColumnDesc<std::string>(colName, colComment, shape, option));
          break;
          /*
                      case TpArrayChar:
                          td.addColumn(ArrayColumnDesc<char>(colName,colComment,
                                                             shape,option));
                          break;
                      case TpArrayUChar:
                          td.addColumn(ArrayColumnDesc<unsigned char>(colName,colComment,
                                                              shape,option));
                          break;
                      case TpArrayShort:
                          td.addColumn(ArrayColumnDesc<short>(colName,colComment,
                                                              shape,option));
                          break;
                      case TpArrayUShort:
                          td.addColumn(ArrayColumnDesc<unsigned short>(colName,colComment,
                                                               shape,option));
                          break;
                      case TpArrayUInt:
                          td.addColumn(ArrayColumnDesc<unsigned int>(colName,colComment,
                                                             shape,option));
                          break;
                      case TpArrayDComplex:
                          td.addColumn(ArrayColumnDesc<DComplex>(colName,colComment,
                                                                 shape,option));
                          break;
          */
        default:
          break;
      }
    }
  } else {
    cerr << "MSTableImpl::addColumnToDesc - Invalid data type: " << colDType << ", " << colName
         << std::endl;
    //	throw(AipsError ("MSTableImpl::addColumnToDesc(...) - "
    //			 "Invalid default data type for specified column"));
  }
  // now add the Unit keywords for non Measure Columns
  // and change the Epoch unit to s (from default of d)
  if ((colMeasure == "" || colMeasure == "Epoch") && colUnit != "") {
    TableQuantumDesc tqd(td, colName, Unit(colUnit));
    tqd.write(td);
  }
  // set the units for Position to "m,m,m" instead of rad,rad,m
  if (colMeasure == "Position" || colMeasure == "uvw") {
    Vector<Unit> vu(3, Unit(colUnit));
    TableQuantumDesc tqd(td, colName, vu);
    tqd.write(td);
  }
}

void MSTableImpl::addKeyToDesc(TableDesc& td, const std::string& keyName, int keyDType,
                               const std::string& keyComment) {
  switch (keyDType) {
    case TpInt:
      td.rwKeywordSet().define(keyName, int(0));
      td.rwKeywordSet().setComment(keyName, keyComment);
      break;
    case TpFloat:
      td.rwKeywordSet().define(keyName, float(0));
      td.rwKeywordSet().setComment(keyName, keyComment);
      break;
    case TpString:
      td.rwKeywordSet().define(keyName, "");
      td.rwKeywordSet().setComment(keyName, keyComment);
      break;

    case TpTable:
      // # cannot define tables in TableDesc (only in actual Table)
      // #	td.rwKeywordSet().keysTable()(keywordName(key)) = Table();
      // #	td.rwKeywordSet().comment(keywordName(key)) =
      // #	    keywordStandardComment(key);
      break;
    default:
      cerr << "Data type: " << keyDType << ", " << keyName << "not handled" << std::endl;
      //	throw(AipsError ("MSTableImpl::addKeyToDesc(...) - "
      //			 "Data type not handled"));
  }
}

void MSTableImpl::addColumnCompression(TableDesc& td, const std::string& colName, bool autoScale,
                                       const std::string& type) {
  // Check if the column name exists in the description.
  // Check it is a Float or Complex array.
  AlwaysAssert(td.isColumn(colName), AipsError);
  ColumnDesc& cdesc = td.rwColumnDesc(colName);
  DataType dtype = cdesc.trueDataType();
  AlwaysAssert(dtype == TpArrayFloat || dtype == TpArrayComplex, AipsError);
  if (dtype == TpArrayFloat) {
    td.addColumn(ArrayColumnDesc<short>(colName + "_COMPRESSED", "", cdesc.dataManagerType(),
                                        cdesc.dataManagerGroup(), cdesc.ndim(), cdesc.options()));
    cdesc.rwKeywordSet().define("CompressFloat_AutoScale", autoScale);
    cdesc.rwKeywordSet().define("CompressFloat_Type", type);
  } else {
    td.addColumn(ArrayColumnDesc<int>(colName + "_COMPRESSED", "", cdesc.dataManagerType(),
                                      cdesc.dataManagerGroup(), cdesc.ndim(), cdesc.options()));
    cdesc.rwKeywordSet().define("CompressComplex_AutoScale", autoScale);
    cdesc.rwKeywordSet().define("CompressComplex_Type", type);
  }
  if (cdesc.shape().nelements() > 0) {
    ColumnDesc& cd = td.rwColumnDesc(colName + "_COMPRESSED");
    cd.setShape(cdesc.shape());
  }
  td.addColumn(ScalarColumnDesc<float>(colName + "_SCALE"));
  td.addColumn(ScalarColumnDesc<float>(colName + "_OFFSET"));
}

SetupNewTable& MSTableImpl::setupCompression(SetupNewTable& newtab) {
  // Loop through all columns of the description.
  // If compression is needed (defined by keyword CompressX_AutoScale)
  // create a compression engine, bind the compressed column to the
  // data manager of the original column, and bind the column to the engine.
  const TableDesc& td = newtab.tableDesc();
  for (unsigned int i = 0; i < td.ncolumn(); i++) {
    const ColumnDesc& cdesc = td[i];
    const TableRecord& keyset = cdesc.keywordSet();
    std::string cname;
    if (keyset.isDefined("CompressFloat_AutoScale")) {
      cname = cdesc.name() + "_COMPRESSED";
      CompressFloat engine(cdesc.name(), cname, cdesc.name() + "_SCALE", cdesc.name() + "_OFFSET",
                           keyset.asBool("CompressFloat_AutoScale"));
      newtab.bindColumn(cname, cdesc.name());
      newtab.bindColumn(cdesc.name(), engine);
    } else if (keyset.isDefined("CompressComplex_AutoScale")) {
      cname = cdesc.name() + "_COMPRESSED";
      std::string type = keyset.asString("CompressComplex_Type");
      if (type == "SD") {
        CompressComplexSD engine(cdesc.name(), cname, cdesc.name() + "_SCALE",
                                 cdesc.name() + "_OFFSET",
                                 keyset.asBool("CompressComplex_AutoScale"));
        newtab.bindColumn(cname, cdesc.name());
        newtab.bindColumn(cdesc.name(), engine);
      } else {
        CompressComplex engine(cdesc.name(), cname, cdesc.name() + "_SCALE",
                               cdesc.name() + "_OFFSET",
                               keyset.asBool("CompressComplex_AutoScale"));
        newtab.bindColumn(cname, cdesc.name());
        newtab.bindColumn(cdesc.name(), engine);
      }
    }
    // If the column is used in a hypercolumn definition, change it
    // to contain the compressed column.
    if (!cname.empty()) {
      std::map<std::string, std::string> old2new;
      old2new.insert(std::make_pair(cdesc.name(), cname));
      newtab.adjustHypercolumns(old2new, true);
    }
  }
  return newtab;
}

void MSTableImpl::colMapDef(std::map<int, std::string>& columnMap, std::map<int, int>& colDTypeMap,
                            std::map<int, std::string>& colCommentMap,
                            std::map<int, std::string>& colUnitMap,
                            std::map<int, std::string>& colMeasureTypeMap, int col,
                            const std::string& colName, int colType, const std::string& colComment,
                            const std::string& colUnit, const std::string& colMeasureType) {
  columnMap[col] = colName;
  colDTypeMap[col] = colType;
  colCommentMap[col] = colComment;
  colUnitMap[col] = colUnit;
  colMeasureTypeMap[col] = colMeasureType;
}

void MSTableImpl::keyMapDef(std::map<int, std::string>& keywordMap, std::map<int, int>& keyDTypeMap,
                            std::map<int, std::string>& keyCommentMap, int key,
                            const std::string& keyName, int keyType,
                            const std::string& keyComment) {
  keywordMap[key] = keyName;
  keyDTypeMap[key] = keyType;
  keyCommentMap[key] = keyComment;
}

bool MSTableImpl::validate(const TableDesc& tabDesc, const TableDesc& requiredTD) {
  bool eqDTypes;
  bool temp = tabDesc.columnDescSet().isSuperset(requiredTD.columnDescSet(), eqDTypes);
#if defined(AIPS_DEBUG)
  if (!temp) {
    cerr << "MSTableImpl::validate - tabDesc not superset of requiredTD" << std::endl;
  }
#endif
  // check all of the UNIT and MEASINFO-Type values against
  // the standard values
  bool detail = true;
  unsigned int colnr = 0;
  Vector<std::string> colNames(requiredTD.columnNames());
  unsigned int ncol = colNames.nelements();
  while (temp && eqDTypes && detail && colnr < ncol) {
    TableRecord keySet = tabDesc[colNames(colnr)].keywordSet();
    TableRecord reqKeySet = requiredTD[colNames(colnr)].keywordSet();
    // check the units if defined
    if (reqKeySet.isDefined("QuantumUnits")) {
      detail = keySet.isDefined("QuantumUnits");
#if defined(AIPS_DEBUG)
      if (!detail) {
        cerr << "MSTableImpl::validate - column " << colNames(colnr) << " doesn't have QuantumUnits"
             << std::endl;
      }
#endif
      if (detail)
        detail =
            allEQ(keySet.asArrayString("QuantumUnits"), reqKeySet.asArrayString("QuantumUnits"));
#if defined(AIPS_DEBUG)
      //*** testing
      //	  cerr << "Column "<<colNames(colnr)<<" has QuantumUnits "<<
      //	    keySet.asArrayString("QuantumUnits")<<std::endl;
      //*** testing
      if (!detail) {
        cerr << "MSTableImpl::validate - column " << colNames(colnr)
             << " has invalid QuantumUnits: " << keySet.asArrayString("QuantumUnits") << std::endl;
      }
#endif
      // check Measure type if defined
      if (reqKeySet.isDefined("MEASINFO")) {
        detail = keySet.isDefined("MEASINFO");
#if defined(AIPS_DEBUG)
        if (!detail) {
          cerr << "MSTableImpl::validate - column " << colNames(colnr) << " doesn't have MEASINFO"
               << std::endl;
        }
#endif
        if (detail) {
          detail = reqKeySet.asRecord("MEASINFO").asString("type") ==
                   keySet.asRecord("MEASINFO").asString("type");
        }
#if defined(AIPS_DEBUG)
        if (!detail) {
          cerr << "MSTableImpl::validate - column " << colNames(colnr)
               << " has invalid MEASURE TYPE: " << keySet.asRecord("MEASINFO").asString("type")
               << std::endl;
        }
#endif
      }
    }
    colnr++;
  }
  return temp && eqDTypes && detail;
}

bool MSTableImpl::validate(const TableRecord& tabRec, const TableDesc& requiredTD) {
  bool eqDTypes;
  bool temp = tabRec.description().isSuperset(requiredTD.keywordSet().description(), eqDTypes);
  return temp && eqDTypes;
}

Table MSTableImpl::referenceCopy(const Table& tab, const std::string& newTableName,
                                 const Block<std::string>& writableColumns) {
  TableDesc td(tab.tableDesc());
  SetupNewTable setup(newTableName, td, Table::New);
  ForwardColumnEngine fwdEngine(tab);
  StManAipsIO aipsStMan;
  // first bind all columns to the forwarding engine
  setup.bindAll(fwdEngine);
  // now bind columns specified to AipsIO storage manager
  for (unsigned int i = 0; i < writableColumns.nelements(); i++) {
    setup.bindColumn(writableColumns[i], aipsStMan);
  }
  Table msTab(setup, tab.nrow());
  msTab.rwKeywordSet() = tab.keywordSet();
  return msTab;
}

MSTableMaps MSTableImpl::initMaps(MSMainEnums*) { return MeasurementSet::initMaps(); }
MSTableMaps MSTableImpl::initMaps(MSAntennaEnums*) { return MSAntenna::initMaps(); }
MSTableMaps MSTableImpl::initMaps(MSDataDescriptionEnums*) { return MSDataDescription::initMaps(); }
MSTableMaps MSTableImpl::initMaps(MSDopplerEnums*) { return MSDoppler::initMaps(); }
MSTableMaps MSTableImpl::initMaps(MSFeedEnums*) { return MSFeed::initMaps(); }
MSTableMaps MSTableImpl::initMaps(MSFieldEnums*) { return MSField::initMaps(); }
MSTableMaps MSTableImpl::initMaps(MSFlagCmdEnums*) { return MSFlagCmd::initMaps(); }
MSTableMaps MSTableImpl::initMaps(MSFreqOffsetEnums*) { return MSFreqOffset::initMaps(); }
MSTableMaps MSTableImpl::initMaps(MSHistoryEnums*) { return MSHistory::initMaps(); }
MSTableMaps MSTableImpl::initMaps(MSObservationEnums*) { return MSObservation::initMaps(); }
MSTableMaps MSTableImpl::initMaps(MSPointingEnums*) { return MSPointing::initMaps(); }
MSTableMaps MSTableImpl::initMaps(MSPolarizationEnums*) { return MSPolarization::initMaps(); }
MSTableMaps MSTableImpl::initMaps(MSProcessorEnums*) { return MSProcessor::initMaps(); }
MSTableMaps MSTableImpl::initMaps(MSSourceEnums*) { return MSSource::initMaps(); }
MSTableMaps MSTableImpl::initMaps(MSSpectralWindowEnums*) { return MSSpectralWindow::initMaps(); }
MSTableMaps MSTableImpl::initMaps(MSStateEnums*) { return MSState::initMaps(); }
MSTableMaps MSTableImpl::initMaps(MSSysCalEnums*) { return MSSysCal::initMaps(); }
MSTableMaps MSTableImpl::initMaps(MSWeatherEnums*) { return MSWeather::initMaps(); }

}  // namespace casacore
