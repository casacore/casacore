// # ColumnsIndexArray.cc: Index to a table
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

// # Includes
#include <casacore/tables/Tables/ColumnsIndexArray.h>
#include <casacore/tables/Tables/ColumnsIndex.h>
#include <casacore/tables/Tables/TableDesc.h>
#include <casacore/tables/Tables/TableLocker.h>
#include <casacore/tables/Tables/ColumnDesc.h>
#include <casacore/tables/Tables/ArrayColumn.h>
#include <casacore/casa/Arrays/ArrayMath.h>
#include <casacore/casa/Containers/RecordField.h>
#include <casacore/casa/Utilities/Sort.h>
#include <casacore/casa/Utilities/GenSort.h>
#include <casacore/casa/Utilities/Copy.h>
#include <casacore/casa/Utilities/Assert.h>
#include <casacore/tables/Tables/TableError.h>

#include <string>

namespace casacore {  // # NAMESPACE CASACORE - BEGIN

ColumnsIndexArray::ColumnsIndexArray(const Table& table, const std::string& columnName)
    : itsLowerKeyPtr(nullptr), itsUpperKeyPtr(nullptr) {
  itsTable = table;
  itsNrrow = itsTable.nrow();
  // Add column to the RecordDesc.
  RecordDesc description;
  addColumnToDesc(description, TableColumn(itsTable, columnName));
  makeObjects(description);
  readData();
}

ColumnsIndexArray::ColumnsIndexArray(const ColumnsIndexArray& that)
    : itsLowerKeyPtr(nullptr), itsUpperKeyPtr(nullptr) {
  copy(that);
}

ColumnsIndexArray::~ColumnsIndexArray() { deleteObjects(); }

ColumnsIndexArray& ColumnsIndexArray::operator=(const ColumnsIndexArray& that) {
  copy(that);
  return *this;
}

void ColumnsIndexArray::copy(const ColumnsIndexArray& that) {
  if (this != &that) {
    deleteObjects();
    itsTable = that.itsTable;
    itsNrrow = itsTable.nrow();
    makeObjects(that.itsLowerKeyPtr->description());
  }
}

const std::string& ColumnsIndexArray::columnName() const {
  const RecordDesc& desc = itsLowerKeyPtr->description();
  return desc.name(0);
}

void ColumnsIndexArray::deleteObjects() {
  switch (itsDataType) {
    case TpUChar:
      delete (RecordFieldPtr<unsigned char>*)(itsLowerField);
      delete (RecordFieldPtr<unsigned char>*)(itsUpperField);
      delete (Vector<unsigned char>*)(itsDataVector);
      break;
    case TpShort:
      delete (RecordFieldPtr<short>*)(itsLowerField);
      delete (RecordFieldPtr<short>*)(itsUpperField);
      delete (Vector<short>*)(itsDataVector);
      break;
    case TpInt:
      delete (RecordFieldPtr<int>*)(itsLowerField);
      delete (RecordFieldPtr<int>*)(itsUpperField);
      delete (Vector<int>*)(itsDataVector);
      break;
    case TpUInt:
      delete (RecordFieldPtr<unsigned int>*)(itsLowerField);
      delete (RecordFieldPtr<unsigned int>*)(itsUpperField);
      delete (Vector<unsigned int>*)(itsDataVector);
      break;
    case TpInt64:
      delete (RecordFieldPtr<int64_t>*)(itsLowerField);
      delete (RecordFieldPtr<int64_t>*)(itsUpperField);
      delete (Vector<int64_t>*)(itsDataVector);
      break;
    case TpString:
      delete (RecordFieldPtr<std::string>*)(itsLowerField);
      delete (RecordFieldPtr<std::string>*)(itsUpperField);
      delete (Vector<std::string>*)(itsDataVector);
      break;
    default:
      throw(TableError("ColumnsIndexArray: unsupported data type"));
  }
  itsLowerField = nullptr;
  itsUpperField = nullptr;
  itsDataVector = nullptr;
  itsData = nullptr;
  delete itsLowerKeyPtr;
  delete itsUpperKeyPtr;
  itsLowerKeyPtr = nullptr;
  itsUpperKeyPtr = nullptr;
}

void ColumnsIndexArray::addColumnToDesc(RecordDesc& description, const TableColumn& column) {
  const ColumnDesc& columnDesc = column.columnDesc();
  DataType dataType = columnDesc.dataType();
  itsDataType = dataType;
  if (!columnDesc.isArray()) {
    throw(TableError("ColumnsIndexArray: column " + columnDesc.name() +
                     " should be an array column"));
  }
  description.addField(columnDesc.name(), dataType);
}

void ColumnsIndexArray::makeObjects(const RecordDesc& description) {
  // Create the Record from the description.
  itsLowerKeyPtr = new Record(description);
  itsUpperKeyPtr = new Record(description);
  // Initialize the column and field block.
  itsDataVector = nullptr;
  itsData = nullptr;
  itsLowerField = nullptr;
  itsUpperField = nullptr;
  itsChanged = true;
  // Create the correct column object for each field.
  // Also create a RecordFieldPtr object for each Key.
  // This makes a fast data copy possible.
  itsDataType = description.type(0);
  switch (itsDataType) {
    case TpUChar: {
      itsLowerField = new RecordFieldPtr<unsigned char>(*itsLowerKeyPtr, 0);
      itsUpperField = new RecordFieldPtr<unsigned char>(*itsUpperKeyPtr, 0);
      itsDataVector = new Vector<unsigned char>;
      break;
    }
    case TpShort: {
      itsLowerField = new RecordFieldPtr<short>(*itsLowerKeyPtr, 0);
      itsUpperField = new RecordFieldPtr<short>(*itsUpperKeyPtr, 0);
      itsDataVector = new Vector<short>;
      break;
    }
    case TpInt: {
      itsLowerField = new RecordFieldPtr<int>(*itsLowerKeyPtr, 0);
      itsUpperField = new RecordFieldPtr<int>(*itsUpperKeyPtr, 0);
      itsDataVector = new Vector<int>;
      break;
    }
    case TpUInt: {
      itsLowerField = new RecordFieldPtr<unsigned int>(*itsLowerKeyPtr, 0);
      itsUpperField = new RecordFieldPtr<unsigned int>(*itsUpperKeyPtr, 0);
      itsDataVector = new Vector<unsigned int>;
      break;
    }
    case TpInt64: {
      itsLowerField = new RecordFieldPtr<int64_t>(*itsLowerKeyPtr, 0);
      itsUpperField = new RecordFieldPtr<int64_t>(*itsUpperKeyPtr, 0);
      itsDataVector = new Vector<int64_t>;
      break;
    }
    case TpString: {
      itsLowerField = new RecordFieldPtr<std::string>(*itsLowerKeyPtr, 0);
      itsUpperField = new RecordFieldPtr<std::string>(*itsUpperKeyPtr, 0);
      itsDataVector = new Vector<std::string>;
      break;
    }
    default:
      throw(TableError("ColumnsIndexArray: unsupported data type"));
  }
}

void ColumnsIndexArray::readData() {
  // Acquire a lock if needed.
  TableLocker locker(itsTable, FileLocker::Read);
  rownr_t nrrow = itsTable.nrow();
  if (nrrow != itsNrrow) {
    itsChanged = true;
    itsNrrow = nrrow;
  }
  if (!itsChanged) {
    return;
  }
  Sort sort;
  bool deleteIt;
  const RecordDesc& desc = itsLowerKeyPtr->description();
  const std::string& name = desc.name(0);
  switch (itsDataType) {
    case TpUChar: {
      Vector<unsigned char>* vecptr = (Vector<unsigned char>*)itsDataVector;
      getArray(*vecptr, name);
      itsData = vecptr->getStorage(deleteIt);
      sort.sortKey(itsData, desc.type(0));
      break;
    }
    case TpShort: {
      Vector<short>* vecptr = (Vector<short>*)itsDataVector;
      getArray(*vecptr, name);
      itsData = vecptr->getStorage(deleteIt);
      sort.sortKey(itsData, desc.type(0));
      break;
    }
    case TpInt: {
      Vector<int>* vecptr = (Vector<int>*)itsDataVector;
      getArray(*vecptr, name);
      itsData = vecptr->getStorage(deleteIt);
      sort.sortKey(itsData, desc.type(0));
      break;
    }
    case TpUInt: {
      Vector<unsigned int>* vecptr = (Vector<unsigned int>*)itsDataVector;
      getArray(*vecptr, name);
      itsData = vecptr->getStorage(deleteIt);
      sort.sortKey(itsData, desc.type(0));
      break;
    }
    case TpInt64: {
      Vector<int64_t>* vecptr = (Vector<int64_t>*)itsDataVector;
      getArray(*vecptr, name);
      itsData = vecptr->getStorage(deleteIt);
      sort.sortKey(itsData, desc.type(0));
      break;
    }
    case TpString: {
      Vector<std::string>* vecptr = (Vector<std::string>*)itsDataVector;
      getArray(*vecptr, name);
      itsData = vecptr->getStorage(deleteIt);
      sort.sortKey(itsData, desc.type(0));
      break;
    }
    default:
      throw(TableError("ColumnsIndexArray: unsupported data type"));
  }
  // Sort the data if needed.
  // Otherwise fill the index vector with 0..n.
  sort.sort(itsDataIndex, itsRownrs.nelements());
  // Determine all unique keys (itsUniqueIndex will contain the index of
  // each first unique entry in itsDataIndex).
  sort.unique(itsUniqueIndex, itsDataIndex);
  itsDataInx = itsDataIndex.getStorage(deleteIt);
  itsUniqueInx = itsUniqueIndex.getStorage(deleteIt);
  itsChanged = false;
}

rownr_t ColumnsIndexArray::bsearch(bool& found, void* fieldPtr) const {
  found = false;
  int64_t lower = 0;
  int64_t upper = itsUniqueIndex.nelements() - 1;
  int64_t middle = 0;
  while (lower <= upper) {
    middle = (upper + lower) / 2;
    int cmp = compare(fieldPtr, itsData, itsDataType, itsDataInx[itsUniqueInx[middle]]);
    if (cmp < 0) {
      upper = middle - 1;  // go to left
    } else if (cmp > 0) {
      middle++;
      lower = middle;  // go to right
    } else {
      found = true;
      break;
    }
  }
  return middle;
}

int ColumnsIndexArray::compare(void* fieldPtr, void* dataPtr, int dataType, rownr_t index) {
  switch (dataType) {
    case TpUChar: {
      const unsigned char left = *(*(RecordFieldPtr<unsigned char>*)(fieldPtr));
      const unsigned char right = ((const unsigned char*)(dataPtr))[index];
      if (left < right) {
        return -1;
      } else if (left > right) {
        return 1;
      }
      break;
    }
    case TpShort: {
      const short left = *(*(RecordFieldPtr<short>*)(fieldPtr));
      const short right = ((const short*)(dataPtr))[index];
      if (left < right) {
        return -1;
      } else if (left > right) {
        return 1;
      }
      break;
    }
    case TpInt: {
      const int left = *(*(RecordFieldPtr<int>*)(fieldPtr));
      const int right = ((const int*)(dataPtr))[index];
      if (left < right) {
        return -1;
      } else if (left > right) {
        return 1;
      }
      break;
    }
    case TpUInt: {
      const unsigned int left = *(*(RecordFieldPtr<unsigned int>*)(fieldPtr));
      const unsigned int right = ((const unsigned int*)(dataPtr))[index];
      if (left < right) {
        return -1;
      } else if (left > right) {
        return 1;
      }
      break;
    }
    case TpInt64: {
      const int64_t left = *(*(RecordFieldPtr<int64_t>*)(fieldPtr));
      const int64_t right = ((const int64_t*)(dataPtr))[index];
      if (left < right) {
        return -1;
      } else if (left > right) {
        return 1;
      }
      break;
    }
    case TpString: {
      const std::string& left = *(*(RecordFieldPtr<std::string>*)(fieldPtr));
      const std::string& right = ((const std::string*)(dataPtr))[index];
      if (left < right) {
        return -1;
      } else if (left > right) {
        return 1;
      }
      break;
    }
    default:
      throw(TableError("ColumnsIndexArray: unsupported data type"));
  }
  return 0;
}

rownr_t ColumnsIndexArray::getRowNumber(bool& found, const Record& key) {
  ColumnsIndex::copyKeyField(itsLowerField, itsDataType, key);
  return getRowNumber(found);
}

rownr_t ColumnsIndexArray::getRowNumber(bool& found) {
  if (!isUnique()) {
    throw(
        TableError("ColumnsIndexArray::getRowNumber only possible "
                   "when the index keys are unique"));
  }
  // Read the data (if needed).
  readData();
  rownr_t inx = bsearch(found, itsLowerField);
  if (found) {
    inx = itsRownrs[itsDataInx[inx]];
  }
  return inx;
}

RowNumbers ColumnsIndexArray::getRowNumbers(const Record& key, bool unique) {
  ColumnsIndex::copyKeyField(itsLowerField, itsDataType, key);
  return getRowNumbers(unique);
}

RowNumbers ColumnsIndexArray::getRowNumbers(bool unique) {
  // Read the data (if needed).
  readData();
  bool found;
  rownr_t inx = bsearch(found, itsLowerField);
  RowNumbers rows;
  if (found) {
    fillRowNumbers(rows, inx, inx + 1, unique);
  }
  return rows;
}

RowNumbers ColumnsIndexArray::getRowNumbers(const Record& lowerKey, const Record& upperKey,
                                            bool lowerInclusive, bool upperInclusive, bool unique) {
  ColumnsIndex::copyKeyField(itsLowerField, itsDataType, lowerKey);
  ColumnsIndex::copyKeyField(itsUpperField, itsDataType, upperKey);
  return getRowNumbers(lowerInclusive, upperInclusive, unique);
}

RowNumbers ColumnsIndexArray::getRowNumbers(bool lowerInclusive, bool upperInclusive, bool unique) {
  // Read the data (if needed).
  readData();
  bool found;
  // Try to find the lower key. If not found, bsearch is giving the
  // index of the next higher key.
  // So increment the start index if found and is not to be included.
  rownr_t start = bsearch(found, itsLowerField);
  if (found && !lowerInclusive) {
    start++;
  }
  // Try to find the upper key.
  // Increment the end index such that it is not inclusive
  // (thus increment if the found end index is to be included).
  rownr_t end = bsearch(found, itsUpperField);
  if (found && upperInclusive) {
    end++;
  }
  RowNumbers rows;
  if (start < end) {
    fillRowNumbers(rows, start, end, unique);
  }
  return rows;
}

void ColumnsIndexArray::fillRowNumbers(Vector<rownr_t>& rows, rownr_t start, rownr_t end,
                                       bool unique) const {
  start = itsUniqueInx[start];
  if (end < itsUniqueIndex.nelements()) {
    end = itsUniqueInx[end];
  } else {
    end = itsDataIndex.nelements();
  }
  rownr_t nr = end - start;
  rows.resize(nr);
  bool deleteIt;
  rownr_t* rowStorage = rows.getStorage(deleteIt);
  for (rownr_t i = 0; i < nr; i++) {
    rowStorage[i] = itsRownrs[itsDataInx[start + i]];
  }
  rows.putStorage(rowStorage, deleteIt);
  if (unique) {
    rownr_t nrrow = GenSort<rownr_t>::sort(rows, Sort::Ascending, Sort::NoDuplicates);
    rows.resize(nrrow, true);
  }
}

void ColumnsIndexArray::setChanged() { itsChanged = true; }

void ColumnsIndexArray::setChanged(const std::string& columnName) {
  const RecordDesc& desc = itsLowerKeyPtr->description();
  if (desc.name(0) == columnName) {
    itsChanged = true;
  }
}

void ColumnsIndexArray::getArray(Vector<unsigned char>& result, const std::string& name) {
  ArrayColumn<unsigned char> arrCol(itsTable, name);
  rownr_t nrrow = arrCol.nrow();
  if (nrrow > 0) {
    Block<rownr_t> nrel(nrrow, rownr_t(0));
    Array<unsigned char> arr = arrCol(0);
    rownr_t npts = arr.nelements();
    nrel[0] = npts;
    result.resize(nrrow * npts);
    objmove(result.data(), arr.data(), npts);
    for (rownr_t i = 1; i < nrrow; i++) {
      if (arrCol.isDefined(i)) {
        Array<unsigned char> arr = arrCol(i);
        rownr_t n = arr.nelements();
        nrel[i] = n;
        if (npts + n > result.nelements()) {
          result.resize(npts + n, true);
        }
        objmove(result.data() + npts, arr.data(), n);
        npts += n;
      }
    }
    result.resize(npts, true);
    fillRownrs(npts, nrel);
  }
}

void ColumnsIndexArray::getArray(Vector<short>& result, const std::string& name) {
  ArrayColumn<short> arrCol(itsTable, name);
  rownr_t nrrow = arrCol.nrow();
  if (nrrow > 0) {
    Block<rownr_t> nrel(nrrow, rownr_t(0));
    Array<short> arr = arrCol(0);
    rownr_t npts = arr.nelements();
    nrel[0] = npts;
    result.resize(nrrow * npts);
    objmove(result.data(), arr.data(), npts);
    for (rownr_t i = 1; i < nrrow; i++) {
      if (arrCol.isDefined(i)) {
        Array<short> arr = arrCol(i);
        rownr_t n = arr.nelements();
        nrel[i] = n;
        if (npts + n > result.nelements()) {
          result.resize(npts + n, true);
        }
        objmove(result.data() + npts, arr.data(), n);
        npts += n;
      }
    }
    result.resize(npts, true);
    fillRownrs(npts, nrel);
  }
}

void ColumnsIndexArray::getArray(Vector<int>& result, const std::string& name) {
  ArrayColumn<int> arrCol(itsTable, name);
  rownr_t nrrow = arrCol.nrow();
  if (nrrow > 0) {
    Block<rownr_t> nrel(nrrow, rownr_t(0));
    Array<int> arr = arrCol(0);
    rownr_t npts = arr.nelements();
    nrel[0] = npts;
    result.resize(nrrow * npts);
    objmove(result.data(), arr.data(), npts);
    for (rownr_t i = 1; i < nrrow; i++) {
      if (arrCol.isDefined(i)) {
        Array<int> arr = arrCol(i);
        rownr_t n = arr.nelements();
        nrel[i] = n;
        if (npts + n > result.nelements()) {
          result.resize(npts + n, true);
        }
        objmove(result.data() + npts, arr.data(), n);
        npts += n;
      }
    }
    result.resize(npts, true);
    fillRownrs(npts, nrel);
  }
}

void ColumnsIndexArray::getArray(Vector<unsigned int>& result, const std::string& name) {
  ArrayColumn<unsigned int> arrCol(itsTable, name);
  rownr_t nrrow = arrCol.nrow();
  if (nrrow > 0) {
    Block<rownr_t> nrel(nrrow, rownr_t(0));
    Array<unsigned int> arr = arrCol(0);
    rownr_t npts = arr.nelements();
    nrel[0] = npts;
    result.resize(nrrow * npts);
    objmove(result.data(), arr.data(), npts);
    for (rownr_t i = 1; i < nrrow; i++) {
      if (arrCol.isDefined(i)) {
        Array<unsigned int> arr = arrCol(i);
        rownr_t n = arr.nelements();
        nrel[i] = n;
        if (npts + n > result.nelements()) {
          result.resize(npts + n, true);
        }
        objmove(result.data() + npts, arr.data(), n);
        npts += n;
      }
    }
    result.resize(npts, true);
    fillRownrs(npts, nrel);
  }
}

void ColumnsIndexArray::getArray(Vector<int64_t>& result, const std::string& name) {
  ArrayColumn<int64_t> arrCol(itsTable, name);
  rownr_t nrrow = arrCol.nrow();
  if (nrrow > 0) {
    Block<rownr_t> nrel(nrrow, rownr_t(0));
    Array<int64_t> arr = arrCol(0);
    rownr_t npts = arr.nelements();
    nrel[0] = npts;
    result.resize(nrrow * npts);
    objmove(result.data(), arr.data(), npts);
    for (rownr_t i = 1; i < nrrow; i++) {
      if (arrCol.isDefined(i)) {
        Array<int64_t> arr = arrCol(i);
        rownr_t n = arr.nelements();
        nrel[i] = n;
        if (npts + n > result.nelements()) {
          result.resize(npts + n, true);
        }
        objmove(result.data() + npts, arr.data(), n);
        npts += n;
      }
    }
    result.resize(npts, true);
    fillRownrs(npts, nrel);
  }
}

void ColumnsIndexArray::getArray(Vector<std::string>& result, const std::string& name) {
  ArrayColumn<std::string> arrCol(itsTable, name);
  rownr_t nrrow = arrCol.nrow();
  if (nrrow > 0) {
    Block<rownr_t> nrel(nrrow, rownr_t(0));
    Array<std::string> arr = arrCol(0);
    rownr_t npts = arr.nelements();
    nrel[0] = npts;
    result.resize(nrrow * npts);
    objmove(result.data(), arr.data(), npts);
    for (rownr_t i = 1; i < nrrow; i++) {
      if (arrCol.isDefined(i)) {
        Array<std::string> arr = arrCol(i);
        rownr_t n = arr.nelements();
        nrel[i] = n;
        if (npts + n > result.nelements()) {
          result.resize(npts + n, true);
        }
        objmove(result.data() + npts, arr.data(), n);
        npts += n;
      }
    }
    result.resize(npts, true);
    fillRownrs(npts, nrel);
  }
}

void ColumnsIndexArray::fillRownrs(rownr_t npts, const Block<rownr_t>& nrel) {
  itsRownrs.resize(npts);
  rownr_t* data = itsRownrs.storage();
  for (rownr_t i = 0; i < nrel.nelements(); i++) {
    rownr_t nr = nrel[i];
    for (rownr_t j = 0; j < nr; j++) {
      *data++ = i;
    }
  }
}

}  // namespace casacore
