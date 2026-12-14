// # TableIndexProxy.cc: Holder of table index for the table glish client
// # Copyright (C) 2002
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

#include <casacore/tables/Tables/TableIndexProxy.h>
#include <casacore/tables/Tables/TableProxy.h>
#include <casacore/casa/Arrays/ArrayMath.h>

#include <string>

namespace casacore {  // # NAMESPACE CASACORE - BEGIN

TableIndexProxy::TableIndexProxy(const TableProxy& tablep, const Vector<std::string>& columnNames,
                                 bool noSort)
    : scaIndex_p(nullptr), arrIndex_p(nullptr) {
  if (columnNames.nelements() == 1) {
    const std::string& colName = columnNames(0);
    const TableDesc& td = tablep.table().tableDesc();
    if (td.isColumn(colName) && td[colName].isArray()) {
      arrIndex_p = new ColumnsIndexArray(tablep.table(), colName);
      return;
    }
  }
  scaIndex_p = new ColumnsIndex(tablep.table(), columnNames, nullptr, noSort);
}

TableIndexProxy::TableIndexProxy(const TableIndexProxy& that)
    : scaIndex_p(nullptr), arrIndex_p(nullptr) {
  if (that.scaIndex_p != nullptr) {
    scaIndex_p = new ColumnsIndex(*that.scaIndex_p);
  }
  if (that.arrIndex_p != nullptr) {
    arrIndex_p = new ColumnsIndexArray(*that.arrIndex_p);
  }
}

TableIndexProxy::~TableIndexProxy() {
  delete scaIndex_p;
  delete arrIndex_p;
}

bool TableIndexProxy::isUnique() const {
  if (scaIndex_p != nullptr) {
    return scaIndex_p->isUnique();
  }
  return arrIndex_p->isUnique();
}

Vector<std::string> TableIndexProxy::columnNames() const {
  if (scaIndex_p != nullptr) {
    return scaIndex_p->columnNames();
  }
  Vector<std::string> names(1);
  names(0) = arrIndex_p->columnName();
  return names;
}

void TableIndexProxy::setChanged(const Vector<std::string>& columnNames) {
  if (columnNames.nelements() == 0) {
    if (scaIndex_p != nullptr) {
      scaIndex_p->setChanged();
    } else {
      arrIndex_p->setChanged();
    }
  } else {
    for (unsigned int i = 0; i < columnNames.nelements(); i++) {
      if (scaIndex_p != nullptr) {
        scaIndex_p->setChanged(columnNames(i));
      } else {
        arrIndex_p->setChanged(columnNames(i));
      }
    }
  }
}

int64_t TableIndexProxy::getRowNumber(const Record& key) {
  bool found;
  int64_t rownr;
  if (scaIndex_p != nullptr) {
    rownr = scaIndex_p->getRowNumber(found, key);
  } else {
    rownr = arrIndex_p->getRowNumber(found, key);
  }
  if (!found) {
    rownr = -1;
  }
  return rownr;
}

Vector<int64_t> TableIndexProxy::getRowNumbers(const Record& key) {
  RowNumbers rows;
  if (scaIndex_p != nullptr) {
    rows = scaIndex_p->getRowNumbers(key);
  } else {
    rows = arrIndex_p->getRowNumbers(key);
  }
  Vector<int64_t> rownrs(rows.shape());
  convertArray(rownrs, rows);
  return rownrs;
}

Vector<int64_t> TableIndexProxy::getRowNumbersRange(const Record& lower, const Record& upper,
                                                    bool lowerInclusive, bool upperInclusive) {
  RowNumbers rows;
  if (scaIndex_p != nullptr) {
    rows = scaIndex_p->getRowNumbers(lower, upper, lowerInclusive, upperInclusive);
  } else {
    rows = arrIndex_p->getRowNumbers(lower, upper, lowerInclusive, upperInclusive);
  }
  Vector<int64_t> rownrs(rows.shape());
  convertArray(rownrs, rows);
  return rownrs;
}

}  // namespace casacore
