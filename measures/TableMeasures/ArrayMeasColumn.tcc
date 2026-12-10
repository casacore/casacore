// # Copyright (C) 1997,1998,1999,2000,2001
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

#ifndef MEASURES_ARRAYMEASCOLUMN_TCC
#define MEASURES_ARRAYMEASCOLUMN_TCC

// # Includes
#include <casacore/measures/TableMeasures/ArrayMeasColumn.h>
#include <casacore/measures/TableMeasures/ScalarMeasColumn.h>
#include <casacore/measures/TableMeasures/TableMeasDescBase.h>
#include <casacore/measures/TableMeasures/TableMeasOffsetDesc.h>
#include <casacore/measures/TableMeasures/TableMeasRefDesc.h>
#include <casacore/measures/Measures/MeasConvert.h>
#include <casacore/casa/Quanta/MeasValue.h>
#include <casacore/tables/Tables/ArrayColumn.h>
#include <casacore/tables/Tables/ColumnDesc.h>
#include <casacore/tables/Tables/ScalarColumn.h>
#include <casacore/tables/Tables/Table.h>
#include <casacore/tables/Tables/TableDesc.h>
#include <casacore/tables/Tables/TableError.h>
#include <casacore/casa/Arrays/Vector.h>
#include <casacore/casa/Utilities/Assert.h>
#include <casacore/casa/BasicSL/String.h>

#include <string>

namespace casacore {  // # NAMESPACE CASACORE - BEGIN

template <class M>
ArrayMeasColumn<M>::ArrayMeasColumn()
    : itsDataCol(nullptr),
      itsRefIntCol(nullptr),
      itsArrRefIntCol(nullptr),
      itsRefStrCol(nullptr),
      itsArrRefStrCol(nullptr),
      itsOffsetCol(nullptr),
      itsArrOffsetCol(nullptr) {}

template <class M>
ArrayMeasColumn<M>::ArrayMeasColumn(const Table& tab, const std::string& columnName)
    : TableMeasColumn(tab, columnName),
      itsDataCol(nullptr),
      itsRefIntCol(nullptr),
      itsArrRefIntCol(nullptr),
      itsRefStrCol(nullptr),
      itsArrRefStrCol(nullptr),
      itsOffsetCol(nullptr),
      itsArrOffsetCol(nullptr) {
  const TableMeasDescBase& tmDesc = measDesc();
  AlwaysAssert(M::showMe() == tmDesc.type(), AipsError);
  itsDataCol = new ArrayColumn<double>(tab, columnName);

  // Determine the number of values in the Measure.
  M tMeas;
  itsNvals = tMeas.getValue().getTMRecordValue().nelements();
  AlwaysAssert(itsNvals <= tmDesc.getUnits().size(), AipsError);

  // Set up the reference code component of the MeasRef. It can be variable
  // and therefore stored in a column which may be either an array or scalar
  // column. Additionally, the references may be stored as strings or
  // refcodes.
  if (tmDesc.isRefCodeVariable()) {
    const std::string& rcName = tmDesc.refColumnName();
    const ColumnDesc& cd = tab.tableDesc().columnDesc(rcName);
    if (cd.isScalar()) {
      if (cd.dataType() == TpString) {
        itsRefStrCol = new ScalarColumn<std::string>(tab, rcName);
      } else {
        itsRefIntCol = new ScalarColumn<int>(tab, rcName);
      }
    } else {
      if (cd.dataType() == TpString) {
        itsArrRefStrCol = new ArrayColumn<std::string>(tab, rcName);
      } else {
        itsArrRefIntCol = new ArrayColumn<int>(tab, rcName);
      }
    }
  } else {
    itsMeasRef.set(tmDesc.getRefCode());
  }

  // Set up the offset component of the MeasRef
  if (tmDesc.hasOffset()) {
    if (tmDesc.isOffsetVariable()) {
      const std::string& ocName = tmDesc.offsetColumnName();
      if (tmDesc.isOffsetArray()) {
        itsArrOffsetCol = new ArrayMeasColumn<M>(tab, ocName);
      } else {
        itsOffsetCol = new ScalarMeasColumn<M>(tab, ocName);
      }
    } else {
      itsMeasRef.set(tmDesc.getOffset());
    }
  }
}

template <class M>
ArrayMeasColumn<M>::ArrayMeasColumn(const ArrayMeasColumn<M>& that)
    : TableMeasColumn(),
      itsDataCol(nullptr),
      itsRefIntCol(nullptr),
      itsArrRefIntCol(nullptr),
      itsRefStrCol(nullptr),
      itsArrRefStrCol(nullptr),
      itsOffsetCol(nullptr),
      itsArrOffsetCol(nullptr) {
  reference(that);
}

template <class M>
ArrayMeasColumn<M>::~ArrayMeasColumn() {
  cleanUp();
}

template <class M>
void ArrayMeasColumn<M>::cleanUp() {
  delete itsDataCol;
  delete itsRefIntCol;
  delete itsArrRefIntCol;
  delete itsRefStrCol;
  delete itsArrRefStrCol;
  delete itsOffsetCol;
  delete itsArrOffsetCol;
}

template <class M>
void ArrayMeasColumn<M>::reference(const ArrayMeasColumn<M>& that) {
  cleanUp();
  TableMeasColumn::reference(that);
  itsDataCol = that.itsDataCol;
  itsRefIntCol = that.itsRefIntCol;
  itsArrRefIntCol = that.itsArrRefIntCol;
  itsRefStrCol = that.itsRefStrCol;
  itsArrRefStrCol = that.itsArrRefStrCol;
  itsOffsetCol = that.itsOffsetCol;
  itsArrOffsetCol = that.itsArrOffsetCol;
  itsMeasRef = that.itsMeasRef;
  if (itsDataCol != nullptr) {
    itsDataCol = new ArrayColumn<double>(*itsDataCol);
  }
  if (itsRefIntCol != nullptr) {
    itsRefIntCol = new ScalarColumn<int>(*itsRefIntCol);
  }
  if (itsArrRefIntCol != nullptr) {
    itsArrRefIntCol = new ArrayColumn<int>(*itsArrRefIntCol);
  }
  if (itsRefStrCol != nullptr) {
    itsRefStrCol = new ScalarColumn<std::string>(*itsRefStrCol);
  }
  if (itsArrRefStrCol != nullptr) {
    itsArrRefStrCol = new ArrayColumn<std::string>(*itsArrRefStrCol);
  }
  if (itsOffsetCol != nullptr) {
    itsOffsetCol = new ScalarMeasColumn<M>(*itsOffsetCol);
  }
  if (itsArrOffsetCol != nullptr) {
    itsArrOffsetCol = new ArrayMeasColumn<M>(*itsArrOffsetCol);
  }
}

template <class M>
void ArrayMeasColumn<M>::attach(const Table& tab, const std::string& columnName) {
  reference(ArrayMeasColumn<M>(tab, columnName));
}

template <class M>
void ArrayMeasColumn<M>::get(rownr_t rownr, Array<M>& meas, bool resize) const {
  // This will fail if array in rownr is undefined.
  Array<double> tmpData((*itsDataCol)(rownr));
  bool deleteData;
  const double* d_ptr = tmpData.getStorage(deleteData);
  const double* d_p = d_ptr;

  // Determine the dimensionality of the resulting Array<Measure>.
  IPosition shpt(tmpData.shape());
  IPosition shp;
  if (itsNvals > 1 && shpt.nelements() > 0) {
    if (shpt.nelements() == 1) {
      shp = shpt;
      shp(0) = 1;
    } else {
      shp = shpt.getLast(shpt.nelements() - 1);
    }
  } else {
    shp = shpt;
  }
  if (!shp.isEqual(meas.shape())) {
    if (resize || meas.nelements() == 0) {
      meas.resize(shp);
    } else {
      throw(TableArrayConformanceError("ArrayMeasColumn::get"));
    }
  }
  bool deleteMeas;
  M* meas_p = meas.getStorage(deleteMeas);

  // Set up get() for reference component of measure.  Three possibilities:
  //   1. A column reference is used (itsMeasRef)
  //   2. The reference varies per row and is stored in a ScalarColumn.
  //   3. Ref varies per element of array (hence stored in an ArrayColumn).
  // With options 2 and 3 the reference could be either stored as a string
  // or int.

  MeasRef<M> locMRef = itsMeasRef;
  bool refPerElem = ((itsArrRefIntCol != nullptr) || (itsArrRefStrCol != nullptr));
  bool strRefs = (itsArrRefStrCol != nullptr);
  Array<int> intRefArr;
  Array<std::string> strRefArr;
  const int* r_p = nullptr;
  const std::string* sr_p = nullptr;
  bool deleteRef;
  if (refPerElem) {
    if (strRefs) {
      itsArrRefStrCol->get(rownr, strRefArr, true);
      sr_p = strRefArr.getStorage(deleteRef);
    } else {
      itsArrRefIntCol->get(rownr, intRefArr, true);
      r_p = intRefArr.getStorage(deleteRef);
    }
  } else {
    if (itsRefIntCol != nullptr) {
      locMRef.set(measDesc().getRefDesc().tab2cur((*itsRefIntCol)(rownr)));
    } else if (itsRefStrCol != nullptr) {
      typename M::Types tp;
      M::getType(tp, (*itsRefStrCol)(rownr));
      locMRef.set(tp);
    }
  }

  // Setup for offset component of MeasRef.
  bool offsetPerElem = (itsArrOffsetCol != nullptr);
  Array<M> offsetArr;
  const M* os_p = nullptr;
  bool deleteOffset;
  if (offsetPerElem) {
    itsArrOffsetCol->get(rownr, offsetArr, true);
    os_p = offsetArr.getStorage(deleteOffset);
  } else {
    if (itsOffsetCol != nullptr) {
      locMRef.set((*itsOffsetCol)(rownr));
    }
  }

  // Fill the measure array
  typename M::MVType measVal;
  const Vector<Unit>& units = measDesc().getUnits();
  Vector<Quantum<double>> qvec(itsNvals);
  for (unsigned int j = 0; j < itsNvals; j++) {
    qvec(j).setUnit(units(j));
  }
  unsigned int n = meas.nelements();
  for (unsigned int i = 0; i < n; i++) {
    // get the data component of the measure
    for (unsigned int j = 0; j < itsNvals; j++) {
      qvec(j).setValue(*d_p++);
    }
    measVal.putValue(qvec);
    // the reference
    // Note that MeasRef uses reference semantics when copying.
    // So a separate MeasRef instance for each array element is needed if
    // the reference code or offset varies per element.
    if (!refPerElem && !offsetPerElem) {
      meas_p[i].set(measVal, locMRef);
    } else {
      MeasRef<M> tmpMRef;
      if (refPerElem) {
        if (strRefs) {
          typename M::Types tp;
          M::getType(tp, sr_p[i]);
          tmpMRef.set(tp);
        } else {
          tmpMRef.set(measDesc().getRefDesc().tab2cur(r_p[i]));
        }
      } else {
        tmpMRef.set(locMRef.getType());
      }
      // the offset
      if (offsetPerElem) {
        tmpMRef.set(os_p[i]);
      } else if (locMRef.offset()) {
        tmpMRef.set(M(locMRef.offset()));
      }
      meas_p[i].set(measVal, tmpMRef);
    }
  }

  // clean up
  meas.putStorage(meas_p, deleteMeas);
  tmpData.freeStorage(d_ptr, deleteData);
  if (refPerElem) {
    if (strRefs) {
      strRefArr.freeStorage(sr_p, deleteRef);
    } else {
      intRefArr.freeStorage(r_p, deleteRef);
    }
  }
  if (offsetPerElem) {
    offsetArr.freeStorage(os_p, deleteOffset);
  }
}

template <class M>
Array<M> ArrayMeasColumn<M>::operator()(rownr_t rownr) const {
  Array<M> meas;
  get(rownr, meas);
  return meas;
}

template <class M>
Array<M> ArrayMeasColumn<M>::convert(rownr_t rownr, const MeasRef<M>& measRef) const {
  typename M::Convert conv;
  conv.setOut(measRef);
  return doConvert(rownr, conv);
}

template <class M>
Array<M> ArrayMeasColumn<M>::convert(rownr_t rownr, unsigned int refCode) const {
  typename M::Convert conv;
  conv.setOut(typename M::Types(refCode));
  return doConvert(rownr, conv);
}

template <class M>
Array<M> ArrayMeasColumn<M>::doConvert(rownr_t rownr, typename M::Convert& conv) const {
  Array<M> tmp;
  get(rownr, tmp);
  unsigned int n = tmp.nelements();
  bool deleteIt;
  M* data = tmp.getStorage(deleteIt);
  for (unsigned int i = 0; i < n; i++) {
    data[i] = conv(data[i]);
  }
  tmp.putStorage(data, deleteIt);
  return tmp;
}

template <class M>
void ArrayMeasColumn<M>::setDescRefCode(unsigned int refCode, bool tableMustBeEmpty) {
  Table tab = table();
  if (tableMustBeEmpty && tab.nrow() != 0) {
    throw(
        AipsError("ArrayMeasColumn::setDescRefCode cannot be done; "
                  "the table is not empty"));
  }
  itsDescPtr->resetRefCode(refCode);
  itsDescPtr->write(tab);
  itsMeasRef.set(refCode);
}

template <class M>
void ArrayMeasColumn<M>::setDescOffset(const Measure& offset, bool tableMustBeEmpty) {
  Table tab = table();
  if (tableMustBeEmpty && tab.nrow() != 0) {
    throw(
        AipsError("ArrayMeasColumn::setDescOffset cannot be done; "
                  "the table is not empty"));
  }
  itsDescPtr->resetOffset(offset);
  itsDescPtr->write(tab);
  itsMeasRef.set(offset);
}

template <class M>
void ArrayMeasColumn<M>::setDescUnits(const Vector<Unit>& units, bool tableMustBeEmpty) {
  Table tab = table();
  if (tableMustBeEmpty && tab.nrow() != 0) {
    throw(
        AipsError("ArrayMeasColumn::setDescUnits cannot be done; "
                  "the table is not empty"));
  }
  itsDescPtr->resetUnits(units);
  itsDescPtr->write(tab);
}

template <class M>
void ArrayMeasColumn<M>::put(rownr_t rownr, const Array<M>& meas) {
  // If meas has entries then need to resize the dataColArr to conform
  // to meas.Shape() + one dimension for storing the measure's values.
  const unsigned int n = meas.nelements();
  IPosition shp(meas.shape());
  if (n > 0 && itsNvals > 1) {
    shp.prepend(IPosition(1, itsNvals));
  }
  bool deleteData;
  Array<double> dataArr(shp);
  double* d_ptr = dataArr.getStorage(deleteData);
  double* d_p = d_ptr;
  bool deleteMeas;
  const M* meas_p = meas.getStorage(deleteMeas);

  // Set up put for reference component of measure.  Three possibilities:
  //   1. The reference is non-variable so ignore reference component.
  //   2. The reference varies per row so write reference once using
  //      reference from first measure in the array.  No check is done
  //	  on the reference component of other measures.
  //   3. Ref varies per element of array. An array of references is written.
  // With 2 and 3 references are stored as either Strings or Ints.
  MeasRef<M> locMRef = itsMeasRef;
  bool refPerElem = ((itsArrRefIntCol != nullptr) || (itsArrRefStrCol != nullptr));
  bool strRefs = (itsArrRefStrCol != nullptr);
  Array<int> intRefArr;
  Array<std::string> strRefArr;
  int* r_p;
  std::string* sr_p;
  bool deleteRef;
  if (refPerElem) {
    // References are variable per array element.
    if (strRefs) {
      strRefArr.resize(meas.shape());
      sr_p = strRefArr.getStorage(deleteRef);
    } else {
      intRefArr.resize(meas.shape());
      r_p = intRefArr.getStorage(deleteRef);
    }
  } else if (itsVarRefFlag) {
    // References are variable per row only (thus same for entire array).
    // Use the reference of the first element as the reference.
    // Take care in case the array is empty.
    int tp = 0;
    if (n > 0) {
      tp = meas_p->getRef().getType();
      locMRef.set(tp);
    }
    if (itsRefIntCol != nullptr) {
      unsigned int tabRefCode = measDesc().getRefDesc().cur2tab(tp);
      itsRefIntCol->put(rownr, tabRefCode);
    } else if (itsRefStrCol != nullptr) {
      itsRefStrCol->put(rownr, M::showType(tp));
    }
  }

  // Setup for offset.
  bool offsetPerElem = (itsArrOffsetCol != nullptr);
  Array<M> offsetArr;
  M* os_p;
  bool deleteOffset;
  if (offsetPerElem) {
    // Offsets are variable array element.
    offsetArr.resize(meas.shape());
    os_p = offsetArr.getStorage(deleteOffset);
  } else if (itsVarOffFlag) {
    // Offsets are variable per row only.
    // Use the offset from the first measure (if any).
    const Measure* offptr = nullptr;
    if (n > 0) {
      offptr = meas_p->getRef().offset();
    }
    if (offptr != nullptr) {
      M moff(offptr);
      locMRef.set(moff);
      itsOffsetCol->put(rownr, moff);
    } else
      itsOffsetCol->put(rownr, M());
  }

  // If reference type and offset are variable per element, conversion
  // is not needed.
  const Vector<Unit>& units = measDesc().getUnits();
  Vector<Quantum<double>> qvec;
  for (unsigned int i = 0; i < n; i++) {
    const MeasRef<M>& mref = meas_p[i].getRef();
    unsigned int refCode = mref.getType();
    const Measure* offptr = mref.offset();

    if (refPerElem && offsetPerElem) {
      qvec = meas_p[i].getValue().getTMRecordValue();
    } else {
      if (refPerElem) {
        locMRef.set(refCode);
      }
      if (offsetPerElem) {
        if (offptr != nullptr) {
          locMRef.set(M(offptr));
        } else {
          locMRef.set(M());
        }
      }
      typename M::Convert conv(meas_p[i], locMRef);
      M locMeas = conv();
      qvec = locMeas.getValue().getTMRecordValue();
    }

    if (refPerElem) {
      if (strRefs) {
        sr_p[i] = M::showType(refCode);
      } else {
        r_p[i] = measDesc().getRefDesc().cur2tab(refCode);
      }
    }
    if (offsetPerElem) {
      if (offptr != nullptr) {
        os_p[i] = M(offptr);
      }
    }
    for (unsigned int j = 0; j < itsNvals; j++) {
      *d_p++ = qvec(j).getValue(units(j));
    }
  }

  // Write the real columns.
  dataArr.putStorage(d_ptr, deleteData);
  itsDataCol->put(rownr, dataArr);
  meas.freeStorage(meas_p, deleteMeas);
  if (refPerElem) {
    if (strRefs) {
      strRefArr.putStorage(sr_p, deleteRef);
      itsArrRefStrCol->put(rownr, strRefArr);
    } else {
      intRefArr.putStorage(r_p, deleteRef);
      itsArrRefIntCol->put(rownr, intRefArr);
    }
  }
  if (offsetPerElem) {
    offsetArr.putStorage(os_p, deleteOffset);
    itsArrOffsetCol->put(rownr, offsetArr);
  }
}

}  // namespace casacore

#endif
