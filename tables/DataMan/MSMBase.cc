// # MSMBase.cc: Base class for storage manager for tables using memory
// # Copyright (C) 2003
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

#include <casacore/tables/DataMan/MSMBase.h>
#include <casacore/tables/DataMan/MSMColumn.h>
#include <casacore/tables/DataMan/MSMDirColumn.h>
#include <casacore/tables/DataMan/MSMIndColumn.h>
#include <casacore/tables/DataMan/DataManError.h>
#include <casacore/casa/Utilities/Assert.h>

#include <string>

namespace casacore {  // # NAMESPACE CASACORE - BEGIN

MSMBase::MSMBase() : DataManager(), nrrow_p(0), nrrowCreate_p(0), colSet_p(0), hasPut_p(false) {}

MSMBase::MSMBase(const std::string& storageManagerName)
    : DataManager(),
      stmanName_p(storageManagerName),
      nrrow_p(0),
      nrrowCreate_p(0),
      colSet_p(0),
      hasPut_p(false) {}

MSMBase::MSMBase(const std::string& storageManagerName, const Record&)
    : DataManager(),
      stmanName_p(storageManagerName),
      nrrow_p(0),
      nrrowCreate_p(0),
      colSet_p(0),
      hasPut_p(false) {}

MSMBase::~MSMBase() {
  for (unsigned int i = 0; i < ncolumn(); i++) {
    delete colSet_p[i];
  }
}

DataManager* MSMBase::clone() const {
  MSMBase* smp = new MSMBase(stmanName_p);
  return smp;
}

DataManager* MSMBase::makeObject(const std::string& storageManagerName, const Record& spec) {
  MSMBase* smp = new MSMBase(storageManagerName, spec);
  return smp;
}

std::string MSMBase::dataManagerType() const { return "MemoryStMan"; }

std::string MSMBase::dataManagerName() const { return stmanName_p; }

// # Does the storage manager allow to add rows? (yes)
bool MSMBase::canAddRow() const { return true; }

// # Does the storage manager allow to delete rows? (yes)
bool MSMBase::canRemoveRow() const { return true; }

// # Does the storage manager allow to add columns? (yes)
bool MSMBase::canAddColumn() const { return true; }

// # Does the storage manager allow to delete columns? (yes)
bool MSMBase::canRemoveColumn() const { return true; }

DataManagerColumn* MSMBase::makeScalarColumn(const std::string& columnName, int dataType,
                                             const std::string&) {
  // # Check if data type is not TpOther.
  throwDataTypeOther(columnName, dataType);
  // # Extend colSet_p block if needed.
  if (ncolumn() >= colSet_p.nelements()) {
    colSet_p.resize(colSet_p.nelements() + 32);
  }
  MSMColumn* colp = new MSMColumn(this, dataType, false);
  colSet_p[ncolumn()] = colp;
  return colp;
}
DataManagerColumn* MSMBase::makeDirArrColumn(const std::string& columnName, int dataType,
                                             const std::string&) {
  // # Check if data type is not TpOther.
  throwDataTypeOther(columnName, dataType);
  // # Extend colSet_p block if needed.
  if (ncolumn() >= colSet_p.nelements()) {
    colSet_p.resize(colSet_p.nelements() + 32);
  }
  MSMColumn* colp = new MSMDirColumn(this, dataType);
  colSet_p[ncolumn()] = colp;
  return colp;
}
DataManagerColumn* MSMBase::makeIndArrColumn(const std::string& columnName, int dataType,
                                             const std::string&) {
  // # Check if data type is not TpOther.
  throwDataTypeOther(columnName, dataType);
  // # Extend colSet_p block if needed.
  if (ncolumn() >= colSet_p.nelements()) {
    colSet_p.resize(colSet_p.nelements() + 32);
  }
  MSMColumn* colp = new MSMIndColumn(this, dataType);
  colSet_p[ncolumn()] = colp;
  return colp;
}

bool MSMBase::canReallocateColumns() const { return true; }

DataManagerColumn* MSMBase::reallocateColumn(DataManagerColumn* column) {
  // Replace an indirect column by a direct one if its shape is fixed.
  for (unsigned int i = 0; i < ncolumn(); i++) {
    if (column == colSet_p[i]) {
      MSMColumn* ptr = colSet_p[i];
      if (ptr->isFixedShape()) {
        MSMIndColumn* col = dynamic_cast<MSMIndColumn*>(ptr);
        if (col != nullptr) {
          // Turn a fixed shaped indirect array into a direct array.
          MSMDirColumn* newcol = new MSMDirColumn(this, col->dataType());
          newcol->setShapeColumn(col->columnShape());
          newcol->doCreate(nrrow_p);
          delete col;
          colSet_p[i] = newcol;
          column = newcol;
        }
      }
    }
  }
  return column;
}

void MSMBase::prepare() {
  // Create the rows if needed.
  if (nrrowCreate_p > 0) {
    AlwaysAssert(nrrow_p == 0, AipsError);
    addRow64(nrrowCreate_p);
    nrrowCreate_p = 0;
  }
}

// Note that the column has already been added by makeXXColumn.
// This function is merely for initializing the added column.
void MSMBase::addColumn(DataManagerColumn* colp) {
  for (unsigned int i = 0; i < ncolumn(); i++) {
    if (colp == colSet_p[i]) {
      colSet_p[i]->doCreate(nrrow_p);
      setHasPut();
      return;
    }
  }
  throw DataManInternalError("MSMBase::addColumn, column " + colp->columnName());
}

void MSMBase::removeColumn(DataManagerColumn* colp) {
  for (unsigned int i = 0; i < ncolumn(); i++) {
    if (colSet_p[i] == colp) {
      delete colSet_p[i];
      decrementNcolumn();
      for (unsigned int j = i; j < ncolumn(); j++) {
        colSet_p[j] = colSet_p[j + 1];
      }
      setHasPut();
      return;
    }
  }
  throw DataManInternalError(
      "MSMBase::removeColumn: "
      " column " +
      colp->columnName() + " does not exist");
}

void MSMBase::addRow64(rownr_t nr) {
  // # Add the number of rows to each column.
  for (unsigned int i = 0; i < ncolumn(); i++) {
    colSet_p[i]->addRow(nrrow_p + nr, nrrow_p);
  }
  nrrow_p += nr;
  setHasPut();
}

void MSMBase::removeRow64(rownr_t rownr) {
  for (unsigned int i = 0; i < ncolumn(); i++) {
    colSet_p[i]->remove(rownr);
  }
  nrrow_p--;
  setHasPut();
}

bool MSMBase::flush(AipsIO&, bool) { return false; }

void MSMBase::create64(rownr_t nrrow) {
  // # Do not add the required nr of rows yet.
  //  It is done later in reallocateColumn to avoid that all row data
  //  have to be deleted and allocated again if an IndArrColumn is turned
  //  into a DirArrColumn.
  nrrowCreate_p = nrrow;
}

rownr_t MSMBase::open64(rownr_t tabNrrow, AipsIO&) {
  nrrow_p = tabNrrow;
  // # Create the required nr of rows and initialize them.
  for (unsigned int i = 0; i < ncolumn(); i++) {
    colSet_p[i]->doCreate(tabNrrow);
  }
  return nrrow_p;
}

rownr_t MSMBase::resync64(rownr_t nrrow) {
  // Add or remove rows if it has changed.
  // Note that removing decreases the row number, so the same row number
  // is always used.
  if (nrrow > nrrow_p) {
    addRow64(nrrow - nrrow_p);
  } else {
    rownr_t nr = nrrow_p - nrrow;
    for (rownr_t i = 0; i < nr; i++) {
      removeRow64(nrrow);
    }
  }
  return nrrow_p;
}

void MSMBase::deleteManager() {}

}  // namespace casacore
