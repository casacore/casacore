// # DataManager.cc: Abstract base class for a data manager
// # Copyright (C) 1994,1995,1996,1997,1998,1999,2001,2002,2016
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
#include <casacore/tables/AlternateMans/AntennaPairStMan.h>
#include <casacore/tables/AlternateMans/StokesIStMan.h>
#include <casacore/tables/AlternateMans/UvwStMan.h>
#include <casacore/tables/DataMan/DataManager.h>
#include <casacore/tables/DataMan/DataManagerColumn.h>
#include <casacore/tables/DataMan/StManAipsIO.h>
#include <casacore/tables/DataMan/StandardStMan.h>
#include <casacore/tables/DataMan/IncrementalStMan.h>
#include <casacore/tables/DataMan/TiledDataStMan.h>
#include <casacore/tables/DataMan/TiledCellStMan.h>
#include <casacore/tables/DataMan/TiledColumnStMan.h>
#include <casacore/tables/DataMan/TiledShapeStMan.h>
#include <casacore/tables/DataMan/MemoryStMan.h>
#include <casacore/tables/DataMan/CompressFloat.h>
#include <casacore/tables/DataMan/CompressComplex.h>
#include <casacore/tables/DataMan/MappedArrayEngine.h>
#include <casacore/tables/DataMan/ForwardCol.h>
#include <casacore/tables/DataMan/VirtualTaQLColumn.h>
#include <casacore/tables/DataMan/BitFlagsEngine.h>
#include <casacore/tables/Tables/SetupNewTab.h>
#include <casacore/tables/Tables/Table.h>
#include <casacore/tables/Tables/PlainTable.h>
#include <casacore/casa/Containers/Record.h>
#include <casacore/casa/BasicSL/String.h>
#include <casacore/casa/OS/DynLib.h>
#include <casacore/tables/DataMan/DataManError.h>
#include <casacore/casa/stdio.h>  // for snprintf

#include <algorithm>
#include <limits>
#include <string>

#ifdef HAVE_ADIOS2
#include <casacore/tables/DataMan/Adios2StMan.h>
#endif

#ifdef HAVE_DYSCO
#include <casacore/tables/Dysco/dyscostman.h>
#endif

#ifdef HAVE_SISCO
#include <casacore/tables/AlternateMans/SiscoStMan.h>
#endif

namespace casacore {  // # NAMESPACE CASACORE - BEGIN

DataManager::DataManager()
    : nrcol_p(0),
      seqnr_p(0),
      asBigEndian_p(false),
      tsmOption_p(TSMOption::Buffer, 0, 0),
      clone_p(nullptr) {
  table_p = new Table;
}

DataManager::~DataManager() { delete table_p; }

std::string DataManager::dataManagerName() const { return std::string(); }

void DataManager::dataManagerInfo(Record& info) const {
  info.define("SEQNR", seqnr_p);
  info.defineRecord("SPEC", dataManagerSpec());
}

Record DataManager::dataManagerSpec() const { return Record(); }

Record DataManager::getProperties() const { return Record(); }

void DataManager::setProperties(const Record&) {}

bool DataManager::isStorageManager() const { return true; }

void DataManager::create64(rownr_t nrrow) {
  AlwaysAssert(nrrow <= std::numeric_limits<unsigned int>::max(), AipsError);
  create(static_cast<unsigned int>(nrrow));
}

rownr_t DataManager::open64(rownr_t nrrow, AipsIO& ios) {
  return open1(static_cast<unsigned int>(nrrow), ios);
}

rownr_t DataManager::resync64(rownr_t nrrow) {
  AlwaysAssert(nrrow < std::numeric_limits<unsigned int>::max(), AipsError);
  return resync1(static_cast<unsigned int>(nrrow));
}

unsigned int DataManager::open1(unsigned int nrrow, AipsIO& ios) {
  open(nrrow, ios);
  return nrrow;
}

unsigned int DataManager::resync1(unsigned int nrrow) {
  resync(nrrow);
  return nrrow;
}

void DataManager::create(unsigned int) {
  {
    throw DataManInvOper(
        "DataManager::create not implemented for "
        "data manager type " +
        dataManagerType());
  }
}

void DataManager::open(unsigned int, AipsIO&) {
  {
    throw DataManInvOper(
        "DataManager::open not implemented for "
        "data manager type " +
        dataManagerType());
  }
}

void DataManager::resync(unsigned int) {
  {
    throw DataManInvOper(
        "DataManager::resync not implemented for "
        "data manager type " +
        dataManagerType());
  }
}

void DataManager::reopenRW() {}

void DataManager::setMaximumCacheSize(unsigned int) {}

unsigned int DataManager::cacheSizeInMiB(uint64_t nbytes) {
  const uint64_t mib = nbytes == 0 ? 0 : 1 + (nbytes - 1) / (1024 * 1024);
  return std::min<uint64_t>(mib, std::numeric_limits<unsigned int>::max());
}

void DataManager::setMaximumCacheSizeBytes(uint64_t nbytes) {
  setMaximumCacheSize(cacheSizeInMiB(nbytes));
}

void DataManager::showCacheStatistics(ostream&) const {}

void DataManager::setTsmOption(const TSMOption& tsmOption) {
  AlwaysAssert(!multiFile_p, AipsError);
  tsmOption_p = tsmOption;
}

void DataManager::setMultiFile(const std::shared_ptr<MultiFileBase>& mfile) {
  multiFile_p = mfile;
  // Only caching can be used with a MultiFile.
  if (multiFile_p) {
    tsmOption_p = TSMOption(TSMOption::Cache, 0, tsmOption_p.maxCacheSizeMB());
  }
}

// # Create a column object for a scalar.
// # Check its data type.
DataManagerColumn* DataManager::createScalarColumn(const std::string& columnName, int dataType,
                                                   const std::string& dataTypeId) {
  DataManagerColumn* colPtr = makeScalarColumn(columnName, dataType, dataTypeId);
  colPtr->setColumnName(columnName);
  checkDataType(colPtr, columnName, dataType, dataTypeId);
  colPtr->setIsFixedShape(true);
  nrcol_p++;
  return colPtr;
}
// # Creating a column object for an indirect array.
// # Check its data type.
DataManagerColumn* DataManager::createIndArrColumn(const std::string& columnName, int dataType,
                                                   const std::string& dataTypeId) {
  DataManagerColumn* colPtr = makeIndArrColumn(columnName, dataType, dataTypeId);
  colPtr->setColumnName(columnName);
  checkDataType(colPtr, columnName, dataType, dataTypeId);
  nrcol_p++;
  return colPtr;
}
// # Creating a column object for a direct array.
// # Check its data type.
DataManagerColumn* DataManager::createDirArrColumn(const std::string& columnName, int dataType,
                                                   const std::string& dataTypeId) {
  DataManagerColumn* colPtr = makeDirArrColumn(columnName, dataType, dataTypeId);
  colPtr->setColumnName(columnName);
  checkDataType(colPtr, columnName, dataType, dataTypeId);
  nrcol_p++;
  return colPtr;
}

void DataManager::checkDataType(const DataManagerColumn* colPtr, const std::string& columnName,
                                int dataType, const std::string& dataTypeId) const {
  if (dataType != colPtr->dataType()) {
    throw(DataManInvDT("Column " + columnName + " has data type " + colPtr->dataTypeId() +
                       "; expected " + dataTypeId));
  }
  if (dataType == TpOther) {
    if (dataTypeId != colPtr->dataTypeId()) {
      throw(DataManInvDT("Column " + columnName + " has data type ID " + colPtr->dataTypeId() +
                         "; expected " + dataTypeId));
    }
  }
}

void DataManager::throwDataTypeOther(const std::string& columnName, int dataType) const {
  if (dataType == TpOther) {
    throw(DataManInvOper("Data manager " + dataManagerType() +
                         " does not support data type TpOther"
                         " (in column " +
                         columnName + ")"));
  }
}

bool DataManager::hasMultiFileSupport() const { return false; }

bool DataManager::canReallocateColumns() const { return false; }
DataManagerColumn* DataManager::reallocateColumn(DataManagerColumn* column) { return column; }

// # Compose the keyword name from the given name appended with the
// # sequence number to make the name unique.
std::string DataManager::keywordName(const std::string& keyword) const {
  char strc[8];
  snprintf(strc, sizeof(strc), "_%i", seqnr_p);
  return keyword + strc;
}

// # Compose the file name from the table name followed by the
// # sequence number to make the name unique.
std::string DataManager::fileName() const {
  char strc[8];
  snprintf(strc, sizeof(strc), ".f%i", seqnr_p);
  return table_p->tableName() + "/table" + strc;
}

ByteIO::OpenOption DataManager::fileOption() const {
  return PlainTable::toAipsIOFoption(table_p->tableOption());
}

bool DataManager::isRegular() const { return true; }

void DataManager::linkToTable(Table& tab) { *table_p = tab; }

// # Default prepare does nothing.
void DataManager::prepare() {}

bool DataManager::canAddRow() const { return false; }

bool DataManager::canRemoveRow() const { return false; }

bool DataManager::canAddColumn() const { return false; }

bool DataManager::canRemoveColumn() const { return false; }

bool DataManager::canRenameColumn() const { return true; }

void DataManager::addRow64(rownr_t nrrow) {
  AlwaysAssert(nrrow < std::numeric_limits<unsigned int>::max(), AipsError);
  addRow(static_cast<unsigned int>(nrrow));
}

void DataManager::removeRow64(rownr_t rownr) {
  AlwaysAssert(rownr < std::numeric_limits<unsigned int>::max(), AipsError);
  removeRow(static_cast<unsigned int>(rownr));
}

void DataManager::addRow(unsigned int) {
  throw DataManInvOper(
      "DataManager::addRow not allowed for "
      "data manager type " +
      dataManagerType());
}

void DataManager::removeRow(unsigned int) {
  throw DataManInvOper(
      "DataManager::removeRow not allowed for "
      "data manager type " +
      dataManagerType());
}

void DataManager::addColumn(DataManagerColumn*) {
  throw DataManInvOper(
      "DataManager::addColumn not allowed for "
      "data manager type " +
      dataManagerType());
}

void DataManager::removeColumn(DataManagerColumn*) {
  throw DataManInvOper(
      "DataManager::removeColumn not allowed for "
      "data manager type " +
      dataManagerType());
}

// # Initialize the static map of "constructors".
//  Use a recursive mutex, because loading from a shared library can cause
//  a nested lock.
std::map<std::string, DataManagerCtor> DataManager::theirRegisterMap(initRegisterMap());
std::recursive_mutex DataManager::theirMutex;
// Define the nr of rows fitting in an Int which is used by the data
// managers. Test programs can set it to a lower value to test storing
// 64-bit rownrs without the need of having very large tables.
rownr_t DataManager::MAXROWNR32(2147483647);

// # Register a mapping.
void DataManager::registerCtor(const std::string& type, DataManagerCtor func) {
  std::lock_guard<std::recursive_mutex> lock(theirMutex);
  theirRegisterMap.insert(std::make_pair(type, func));
}

// # Test if the data manager is registered.
bool DataManager::isRegistered(const std::string& type) {
  std::lock_guard<std::recursive_mutex> lock(theirMutex);
  return theirRegisterMap.find(type) != theirRegisterMap.end();
}

// # Get a data manager constructor.
// # Return default function if the data manager is undefined
// # after having tried to load it from a shared library.
DataManagerCtor DataManager::getCtor(const std::string& type) {
  std::lock_guard<std::recursive_mutex> lock(theirMutex);
  std::map<std::string, DataManagerCtor>::const_iterator iter = theirRegisterMap.find(type);
  if (iter != theirRegisterMap.end()) {
    return iter->second;
  }
  // Try to load the data manager from a dynamic library with that name
  // (in lowercase without possible template extension).
  // A < denotes a template name which is discarded.
  // A dot can be used to have a specific library name (so multiple
  // data managers can use the same library).
  std::string libname(type);
  ToLowerCaseInPlace(libname);
  std::string::size_type pos = libname.find_first_of(".<");
  if (pos != std::string::npos) {
    libname = libname.substr(0, pos);
  }
  // Try to load and initialize the dynamic library.
  DynLib dl(libname, std::string("libcasa_"), CASACORE_STRINGIFY(SOVERSION), "register_" + libname,
            false);
  if (dl.getHandle()) {
    // See if registered now.
    iter = theirRegisterMap.find(type);
    if (iter != theirRegisterMap.end()) {
      return iter->second;
    }
  }
  return unknownDataManager;
}

// # The default "ctor" function for unknown data manager type names.
DataManager* DataManager::unknownDataManager(const std::string& type, const Record&) {
  throw DataManUnknownCtor("Data Manager class " + type +
                           " is not registered\n"
                           "  Check (DY)LD_LIBRARY_PATH matches the"
                           " libraries used during the build of " +
                           type);
  return nullptr;
}

// # Register all mappings of the names of classes derived from
// # DataManager to a static function calling the default constructor.
// # The class name is the name as returned by the function dataManagerType.
//  No locking since private and only called by ctor of static member init.
std::map<std::string, DataManagerCtor> DataManager::initRegisterMap() {
  std::map<std::string, DataManagerCtor> regMap;

  theirRegisterMap.insert(std::make_pair("StManAipsIO", StManAipsIO::makeObject));
  theirRegisterMap.insert(std::make_pair("StandardStMan", StandardStMan::makeObject));
  theirRegisterMap.insert(std::make_pair("IncrementalStMan", IncrementalStMan::makeObject));
  theirRegisterMap.insert(std::make_pair("TiledDataStMan", TiledDataStMan::makeObject));
  theirRegisterMap.insert(std::make_pair("TiledCellStMan", TiledCellStMan::makeObject));
  theirRegisterMap.insert(std::make_pair("TiledColumnStMan", TiledColumnStMan::makeObject));
  theirRegisterMap.insert(std::make_pair("TiledShapeStMan", TiledShapeStMan::makeObject));
  theirRegisterMap.insert(std::make_pair("MemoryStMan", MemoryStMan::makeObject));
  theirRegisterMap.insert(std::make_pair("AntennaPairStMan", AntennaPairStMan::makeObject));
  theirRegisterMap.insert(std::make_pair("StokesIStMan", StokesIStMan::makeObject));
  theirRegisterMap.insert(std::make_pair("UvwStMan", UvwStMan::makeObject));
#ifdef HAVE_ADIOS2
  theirRegisterMap.insert(std::make_pair("Adios2StMan", Adios2StMan::makeObject));
#endif

#ifdef HAVE_DYSCO
  theirRegisterMap.insert(std::make_pair("DyscoStMan", dyscostman::DyscoStMan::makeObject));
#endif
#ifdef HAVE_SISCO
  theirRegisterMap.insert(std::make_pair("SiscoStMan", SiscoStMan::makeObject));
#endif

  theirRegisterMap.insert(std::make_pair(CompressFloat::className(), CompressFloat::makeObject));
  theirRegisterMap.insert(
      std::make_pair(CompressComplex::className(), CompressComplex::makeObject));
  theirRegisterMap.insert(
      std::make_pair(CompressComplexSD::className(), CompressComplexSD::makeObject));
  theirRegisterMap.insert(std::make_pair(MappedArrayEngine<Complex, DComplex>::className(),
                                         MappedArrayEngine<Complex, DComplex>::makeObject));
  theirRegisterMap.insert(
      std::make_pair(ForwardColumnEngine::className(), ForwardColumnEngine::makeObject));
  theirRegisterMap.insert(
      std::make_pair(VirtualTaQLColumn::className(), VirtualTaQLColumn::makeObject));
  theirRegisterMap.insert(std::make_pair(BitFlagsEngine<unsigned char>::className(),
                                         BitFlagsEngine<unsigned char>::makeObject));
  theirRegisterMap.insert(
      std::make_pair(BitFlagsEngine<short>::className(), BitFlagsEngine<short>::makeObject));
  theirRegisterMap.insert(
      std::make_pair(BitFlagsEngine<int>::className(), BitFlagsEngine<int>::makeObject));

  return regMap;
}

}  // namespace casacore
