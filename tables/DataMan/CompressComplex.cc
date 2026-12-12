// # CompressComplex.cc: Virtual column engine to scale a table Complex array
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
#include <casacore/tables/DataMan/CompressComplex.h>
#include <casacore/tables/Tables/Table.h>
#include <casacore/tables/Tables/ArrayColumn.h>
#include <casacore/tables/Tables/ColumnDesc.h>
#include <casacore/tables/Tables/TableRecord.h>
#include <casacore/tables/DataMan/DataManError.h>
#include <casacore/casa/Arrays/ArrayIter.h>
#include <casacore/casa/Arrays/Slicer.h>
#include <casacore/casa/Containers/Record.h>
#include <casacore/casa/BasicMath/Math.h>

#include <string>

namespace casacore {  // # NAMESPACE CASACORE - BEGIN

CompressComplex::CompressComplex(const std::string& virtualColumnName,
                                 const std::string& storedColumnName, float scale, float offset)
    : BaseMappedArrayEngine<Complex, int>(virtualColumnName, storedColumnName),
      scale_p(scale),
      offset_p(offset),
      fixed_p(true),
      autoScale_p(false),
      scaleColumn_p(nullptr),
      offsetColumn_p(nullptr) {}

CompressComplex::CompressComplex(const std::string& virtualColumnName,
                                 const std::string& storedColumnName,
                                 const std::string& scaleColumnName,
                                 const std::string& offsetColumnName, bool autoScale)
    : BaseMappedArrayEngine<Complex, int>(virtualColumnName, storedColumnName),
      scaleName_p(scaleColumnName),
      offsetName_p(offsetColumnName),
      scale_p(0.0),
      offset_p(0.0),
      fixed_p(false),
      autoScale_p(autoScale),
      scaleColumn_p(nullptr),
      offsetColumn_p(nullptr) {}

CompressComplex::CompressComplex(const Record& spec)
    : BaseMappedArrayEngine<Complex, int>(),
      scale_p(1.0),
      offset_p(0.0),
      fixed_p(true),
      autoScale_p(false),
      scaleColumn_p(nullptr),
      offsetColumn_p(nullptr) {
  if (spec.isDefined("SOURCENAME") && spec.isDefined("TARGETNAME")) {
    setNames(spec.asString("SOURCENAME"), spec.asString("TARGETNAME"));
    if (spec.isDefined("SCALE") && spec.isDefined("OFFSET")) {
      spec.get("SCALE", scale_p);
      spec.get("OFFSET", offset_p);
    } else {
      spec.get("SCALENAME", scaleName_p);
      spec.get("OFFSETNAME", offsetName_p);
      fixed_p = false;
    }
    if (spec.isDefined("AUTOSCALE")) {
      spec.get("AUTOSCALE", autoScale_p);
    }
  }
}

CompressComplex::CompressComplex(const CompressComplex& that)
    : BaseMappedArrayEngine<Complex, int>(that),
      scaleName_p(that.scaleName_p),
      offsetName_p(that.offsetName_p),
      scale_p(that.scale_p),
      offset_p(that.offset_p),
      fixed_p(that.fixed_p),
      autoScale_p(that.autoScale_p),
      scaleColumn_p(nullptr),
      offsetColumn_p(nullptr) {}

CompressComplex::~CompressComplex() {
  delete scaleColumn_p;
  delete offsetColumn_p;
}

// # Clone the engine object.
DataManager* CompressComplex::clone() const { return new CompressComplex(*this); }

// # Return the type name of the engine (i.e. its class name).
std::string CompressComplex::dataManagerType() const { return className(); }
// # Return the class name.
// # Get the data type names using class ValType.
std::string CompressComplex::className() { return "CompressComplex"; }

std::string CompressComplex::dataManagerName() const { return virtualName(); }

Record CompressComplex::dataManagerSpec() const {
  Record spec;
  spec.define("SOURCENAME", virtualName());
  spec.define("TARGETNAME", storedName());
  if (fixed_p) {
    spec.define("SCALE", scale_p);
    spec.define("OFFSET", offset_p);
  } else {
    spec.define("SCALENAME", scaleName_p);
    spec.define("OFFSETNAME", offsetName_p);
  }
  spec.define("AUTOSCALE", autoScale_p);
  return spec;
}

DataManager* CompressComplex::makeObject(const std::string&, const Record& spec) {
  return new CompressComplex(spec);
}
void CompressComplex::registerClass() { DataManager::registerCtor(className(), makeObject); }

void CompressComplex::create64(rownr_t initialNrrow) {
  BaseMappedArrayEngine<Complex, int>::create64(initialNrrow);
  // Store the various parameters as keywords in this column.
  TableColumn thisCol(table(), virtualName());
  thisCol.rwKeywordSet().define("_CompressComplex_Scale", scale_p);
  thisCol.rwKeywordSet().define("_CompressComplex_Offset", offset_p);
  thisCol.rwKeywordSet().define("_CompressComplex_ScaleName", scaleName_p);
  thisCol.rwKeywordSet().define("_CompressComplex_OffsetName", offsetName_p);
  thisCol.rwKeywordSet().define("_CompressComplex_Fixed", fixed_p);
  thisCol.rwKeywordSet().define("_CompressComplex_AutoScale", autoScale_p);
  thisCol.rwKeywordSet().define("_CompressComplex_Type", "CompressComplex");
}

void CompressComplex::prepare() {
  BaseMappedArrayEngine<Complex, int>::prepare1();
  TableColumn thisCol(table(), virtualName());
  thisCol.keywordSet().get("_CompressComplex_Scale", scale_p);
  thisCol.keywordSet().get("_CompressComplex_Offset", offset_p);
  thisCol.keywordSet().get("_CompressComplex_ScaleName", scaleName_p);
  thisCol.keywordSet().get("_CompressComplex_OffsetName", offsetName_p);
  thisCol.keywordSet().get("_CompressComplex_Fixed", fixed_p);
  thisCol.keywordSet().get("_CompressComplex_AutoScale", autoScale_p);
  // # Allocate column objects to get scale and offset.
  if (!fixed_p) {
    scaleColumn_p = new ScalarColumn<float>(table(), scaleName_p);
    offsetColumn_p = new ScalarColumn<float>(table(), offsetName_p);
  }
  // Do this at the end, because it might call addRow.
  BaseMappedArrayEngine<Complex, int>::prepare2();
}

void CompressComplex::reopenRW() {}

void CompressComplex::addRowInit(rownr_t startRow, rownr_t nrrow) {
  BaseMappedArrayEngine<Complex, int>::addRowInit(startRow, nrrow);
  if (autoScale_p) {
    for (rownr_t i = 0; i < nrrow; i++) {
      scaleColumn_p->put(startRow++, 0.);
    }
  }
}

// Find minimum and maximum.
void CompressComplex::findMinMax(float& minVal, float& maxVal, const Array<Complex>& array) const {
  setNaN(minVal);
  setNaN(maxVal);
  bool deleteIt;
  const Complex* data = array.getStorage(deleteIt);
  const int64_t nr = array.nelements();
  bool firstTime = true;
  for (int64_t i = 0; i < nr; i++) {
    if (isFinite(data[i].real()) && isFinite(data[i].imag())) {
      float tmp = data[i].real();
      if (firstTime) {
        minVal = tmp;
        maxVal = tmp;
        firstTime = false;
      }
      if (tmp < minVal) {
        minVal = tmp;
      } else if (tmp > maxVal) {
        maxVal = tmp;
      }
      tmp = data[i].imag();
      if (tmp < minVal) {
        minVal = tmp;
      } else if (tmp > maxVal) {
        maxVal = tmp;
      }
    }
  }
  array.freeStorage(data, deleteIt);
}

// Find minimum and maximum.
void CompressComplex::makeScaleOffset(float& scale, float& offset, float minVal,
                                      float maxVal) const {
  if (isNaN(minVal)) {
    scale = 0;
    offset = 0;
  } else {
    if (minVal == maxVal) {
      scale = 1;
    } else {
      scale = (maxVal - minVal) / 65534;
    }
    offset = (maxVal + minVal) / 2;
  }
}

// Scale/offset an array for get.
void CompressComplex::scaleOnGet(float scale, float offset, Array<Complex>& array,
                                 const Array<int>& target) {
  bool deleteIn, deleteOut;
  Complex* out = array.getStorage(deleteOut);
  const int* in = target.getStorage(deleteIn);
  const int64_t nr = array.nelements();
  for (int64_t i = 0; i < nr; i++) {
    int r = in[i] / 65536;
    if (r == -32768) {
      setNaN(out[i]);
    } else {
      int im = in[i] - r * 65536;
      if (im < -32768) {
        r -= 1;
        im += 65536;
      } else if (im >= 32768) {
        r += 1;
        im -= 65536;
      }
      out[i] = Complex(r * scale + offset, im * scale + offset);
    }
  }
  target.freeStorage(in, deleteIn);
  array.putStorage(out, deleteOut);
}

// Scale/offset an array for put.
void CompressComplex::scaleOnPut(float scale, float offset, const Array<Complex>& array,
                                 Array<int>& target) {
  bool deleteIn, deleteOut;
  const Complex* in = array.getStorage(deleteIn);
  int* out = target.getStorage(deleteOut);
  const int64_t nr = array.nelements();
  for (int64_t i = 0; i < nr; i++) {
    if (!isFinite(in[i].real()) || !isFinite(in[i].imag())) {
      out[i] = -32768 * 65536;
    } else {
      short s;
      float tmp = (in[i].real() - offset) / scale;
      if (tmp < 0) {
        float f = ceil(tmp - 0.5);
        if (f < -32767) {
          s = -32767;
        } else {
          s = short(f);
        }
      } else {
        float f = floor(tmp + 0.5);
        if (f > 32767) {
          s = 32767;
        } else {
          s = short(f);
        }
      }
      int r = int(s) * 65536;
      tmp = (in[i].imag() - offset) / scale;
      if (tmp < 0) {
        float f = ceil(tmp - 0.5);
        if (f < -32767) {
          s = -32767;
        } else {
          s = short(f);
        }
      } else {
        float f = floor(tmp + 0.5);
        if (f > 32767) {
          s = 32767;
        } else {
          s = short(f);
        }
      }
      out[i] = r + s;
    }
  }
  array.freeStorage(in, deleteIn);
  target.putStorage(out, deleteOut);
}

void CompressComplex::scaleColumnOnGet(Array<Complex>& array, const Array<int>& target) {
  if (fixed_p) {
    scaleOnGet(scale_p, offset_p, array, target);
  } else {
    ArrayIterator<Complex> arrayIter(array, array.ndim() - 1);
    ReadOnlyArrayIterator<int> targetIter(target, target.ndim() - 1);
    rownr_t rownr = 0;
    while (!arrayIter.pastEnd()) {
      scaleOnGet(getScale(rownr), getOffset(rownr), arrayIter.array(), targetIter.array());
      rownr++;
      arrayIter.next();
      targetIter.next();
    }
  }
}

void CompressComplex::scaleColumnOnPut(const Array<Complex>& array, Array<int>& target) {
  if (fixed_p) {
    scaleOnPut(scale_p, offset_p, array, target);
  } else {
    ReadOnlyArrayIterator<Complex> arrayIter(array, array.ndim() - 1);
    ArrayIterator<int> targetIter(target, target.ndim() - 1);
    rownr_t rownr = 0;
    while (!arrayIter.pastEnd()) {
      scaleOnPut(getScale(rownr), getOffset(rownr), arrayIter.array(), targetIter.array());
      rownr++;
      arrayIter.next();
      targetIter.next();
    }
  }
}

void CompressComplex::getArray(rownr_t rownr, Array<Complex>& array) {
  if (!array.shape().isEqual(buffer_p.shape())) {
    buffer_p.resize(array.shape());
  }
  column().baseGet(rownr, buffer_p);
  scaleOnGet(getScale(rownr), getOffset(rownr), array, buffer_p);
}

void CompressComplex::putArray(rownr_t rownr, const Array<Complex>& array) {
  if (!array.shape().isEqual(buffer_p.shape())) {
    buffer_p.resize(array.shape());
  }
  if (!autoScale_p) {
    scaleOnPut(getScale(rownr), getOffset(rownr), array, buffer_p);
  } else {
    float minVal, maxVal;
    findMinMax(minVal, maxVal, array);
    float scale, offset;
    makeScaleOffset(scale, offset, minVal, maxVal);
    scaleColumn_p->put(rownr, scale);
    offsetColumn_p->put(rownr, offset);
    scaleOnPut(scale, offset, array, buffer_p);
  }
  column().basePut(rownr, buffer_p);
}

void CompressComplex::getSlice(rownr_t rownr, const Slicer& slicer, Array<Complex>& array) {
  if (!array.shape().isEqual(buffer_p.shape())) {
    buffer_p.resize(array.shape());
  }
  column().getSlice(rownr, slicer, buffer_p);
  scaleOnGet(getScale(rownr), getOffset(rownr), array, buffer_p);
}

void CompressComplex::putPart(rownr_t rownr, const Slicer& slicer, const Array<Complex>& array,
                              float scale, float offset) {
  if (!array.shape().isEqual(buffer_p.shape())) {
    buffer_p.resize(array.shape());
  }
  scaleOnPut(scale, offset, array, buffer_p);
  column().putSlice(rownr, slicer, buffer_p);
}

void CompressComplex::putFullPart(rownr_t rownr, const Slicer& slicer, Array<Complex>& fullArray,
                                  const Array<Complex>& partArray, float minVal, float maxVal) {
  Array<Complex> subarr = fullArray(slicer.start(), slicer.end(), slicer.stride());
  subarr = partArray;
  float scale, offset;
  makeScaleOffset(scale, offset, minVal, maxVal);
  scaleColumn_p->put(rownr, scale);
  offsetColumn_p->put(rownr, offset);
  if (!fullArray.shape().isEqual(buffer_p.shape())) {
    buffer_p.resize(fullArray.shape());
  }
  scaleOnPut(scale, offset, fullArray, buffer_p);
  column().basePut(rownr, buffer_p);
}

void CompressComplex::putSlice(rownr_t rownr, const Slicer& slicer, const Array<Complex>& array) {
  // If the slice is the entire array, write it as such.
  IPosition shp = shape(rownr);
  if (shp.isEqual(array.shape())) {
    CompressComplex::putArray(rownr, array);
  } else {
    // Get current scale and offset.
    // If no autoscaling, write the part immediately.
    float scale = getScale(rownr);
    float offset = getOffset(rownr);
    if (!autoScale_p) {
      putPart(rownr, slicer, array, scale, offset);
    } else {
      // Determine min/max of new slice.
      // scale==0 means that no array data was written yet.
      // In that case initialize array to NaN if the slice has valid data.
      float minValArr, maxValArr;
      findMinMax(minValArr, maxValArr, array);
      if (scale == 0) {
        if (!isNaN(minValArr)) {
          Array<Complex> arr(shp);
          Complex val;
          setNaN(val);
          arr = val;
          putFullPart(rownr, slicer, arr, array, minValArr, maxValArr);
        }
      } else {
        // Valid data in row.
        // Writing the part will do if no valid data in it or if
        // its min/max is within the current min/max.
        // Otherwise we have to rescale using new min/max.
        float maxValRow = offset + scale * 65534 / 2;
        float minValRow = offset - scale * 65534 / 2;
        if (isNaN(minValArr) || (minValArr >= minValRow && maxValArr <= maxValRow)) {
          putPart(rownr, slicer, array, scale, offset);
        } else {
          Array<Complex> arr(shp);
          CompressComplex::getArray(rownr, arr);
          putFullPart(rownr, slicer, arr, array, min(minValRow, minValArr),
                      max(maxValRow, maxValArr));
        }
      }
    }
  }
}

void CompressComplex::getArrayColumn(Array<Complex>& array) {
  Array<int> target(array.shape());
  column().getColumn(target);
  scaleColumnOnGet(array, target);
}
void CompressComplex::putArrayColumn(const Array<Complex>& array) {
  Array<int> target(array.shape());
  if (!autoScale_p) {
    scaleColumnOnPut(array, target);
    column().putColumn(target);
  } else {
    ReadOnlyArrayIterator<Complex> iter(array, array.ndim() - 1);
    rownr_t nrrow = table().nrow();
    for (rownr_t rownr = 0; rownr < nrrow; rownr++) {
      CompressComplex::putArray(rownr, iter.array());
      iter.next();
    }
  }
}

void CompressComplex::getArrayColumnCells(const RefRows& rownrs, Array<Complex>& array) {
  ArrayIterator<Complex> arrIter(array, array.ndim() - 1);
  RefRowsSliceIter rowsIter(rownrs);
  while (!rowsIter.pastEnd()) {
    rownr_t rownr = rowsIter.sliceStart();
    rownr_t end = rowsIter.sliceEnd();
    rownr_t incr = rowsIter.sliceIncr();
    while (rownr <= end) {
      CompressComplex::getArray(rownr, arrIter.array());
      arrIter.next();
      rownr += incr;
    }
    rowsIter++;
  }
}
void CompressComplex::putArrayColumnCells(const RefRows& rownrs, const Array<Complex>& array) {
  ReadOnlyArrayIterator<Complex> arrIter(array, array.ndim() - 1);
  RefRowsSliceIter rowsIter(rownrs);
  while (!rowsIter.pastEnd()) {
    rownr_t rownr = rowsIter.sliceStart();
    rownr_t end = rowsIter.sliceEnd();
    rownr_t incr = rowsIter.sliceIncr();
    while (rownr <= end) {
      CompressComplex::putArray(rownr, arrIter.array());
      arrIter.next();
      rownr += incr;
    }
    rowsIter++;
  }
}

void CompressComplex::getColumnSlice(const Slicer& slicer, Array<Complex>& array) {
  Array<int> target(array.shape());
  column().getColumn(slicer, target);
  scaleColumnOnGet(array, target);
}

void CompressComplex::putColumnSlice(const Slicer& slicer, const Array<Complex>& array) {
  Array<int> target(array.shape());
  if (!autoScale_p) {
    scaleColumnOnPut(array, target);
    column().putColumn(slicer, target);
  } else {
    ReadOnlyArrayIterator<Complex> iter(array, array.ndim() - 1);
    rownr_t nrrow = table().nrow();
    for (rownr_t rownr = 0; rownr < nrrow; rownr++) {
      CompressComplex::putSlice(rownr, slicer, iter.array());
      iter.next();
    }
  }
}

void CompressComplex::getColumnSliceCells(const RefRows& rownrs, const Slicer& slicer,
                                          Array<Complex>& array) {
  ArrayIterator<Complex> arrIter(array, array.ndim() - 1);
  RefRowsSliceIter rowsIter(rownrs);
  while (!rowsIter.pastEnd()) {
    rownr_t rownr = rowsIter.sliceStart();
    rownr_t end = rowsIter.sliceEnd();
    rownr_t incr = rowsIter.sliceIncr();
    while (rownr <= end) {
      CompressComplex::getSlice(rownr, slicer, arrIter.array());
      arrIter.next();
      rownr += incr;
    }
    rowsIter++;
  }
}
void CompressComplex::putColumnSliceCells(const RefRows& rownrs, const Slicer& slicer,
                                          const Array<Complex>& array) {
  ReadOnlyArrayIterator<Complex> arrIter(array, array.ndim() - 1);
  RefRowsSliceIter rowsIter(rownrs);
  while (!rowsIter.pastEnd()) {
    rownr_t rownr = rowsIter.sliceStart();
    rownr_t end = rowsIter.sliceEnd();
    rownr_t incr = rowsIter.sliceIncr();
    while (rownr <= end) {
      CompressComplex::putSlice(rownr, slicer, arrIter.array());
      arrIter.next();
      rownr += incr;
    }
    rowsIter++;
  }
}

CompressComplexSD::CompressComplexSD(const std::string& virtualColumnName,
                                     const std::string& storedColumnName, float scale, float offset)
    : CompressComplex(virtualColumnName, storedColumnName, scale, offset) {}

CompressComplexSD::CompressComplexSD(const std::string& virtualColumnName,
                                     const std::string& storedColumnName,
                                     const std::string& scaleColumnName,
                                     const std::string& offsetColumnName, bool autoScale)
    : CompressComplex(virtualColumnName, storedColumnName, scaleColumnName, offsetColumnName,
                      autoScale) {}

CompressComplexSD::CompressComplexSD(const Record& spec) : CompressComplex(spec) {
  if (spec.isDefined("SOURCENAME") && spec.isDefined("TARGETNAME")) {
    setNames(spec.asString("SOURCENAME"), spec.asString("TARGETNAME"));
    if (spec.isDefined("SCALE") && spec.isDefined("OFFSET")) {
      spec.get("SCALE", scale_p);
      spec.get("OFFSET", offset_p);
    } else {
      spec.get("SCALENAME", scaleName_p);
      spec.get("OFFSETNAME", offsetName_p);
      fixed_p = false;
    }
    if (spec.isDefined("AUTOSCALE")) {
      spec.get("AUTOSCALE", autoScale_p);
    }
  }
}

CompressComplexSD::CompressComplexSD(const CompressComplexSD& that) : CompressComplex(that) {}

CompressComplexSD::~CompressComplexSD() {}

// # Clone the engine object.
DataManager* CompressComplexSD::clone() const { return new CompressComplexSD(*this); }

// # Return the type name of the engine (i.e. its class name).
std::string CompressComplexSD::dataManagerType() const { return className(); }
// # Return the class name.
// # Get the data type names using class ValType.
std::string CompressComplexSD::className() { return "CompressComplexSD"; }

DataManager* CompressComplexSD::makeObject(const std::string&, const Record& spec) {
  return new CompressComplexSD(spec);
}
void CompressComplexSD::registerClass() { DataManager::registerCtor(className(), makeObject); }

void CompressComplexSD::create64(rownr_t initialNrrow) {
  CompressComplex::create64(initialNrrow);
  // Set the type.
  TableColumn thisCol(table(), virtualName());
  thisCol.rwKeywordSet().define("_CompressComplex_Type", "CompressComplexSD");
}

// Find minimum and maximum.
void CompressComplexSD::findMinMax(float& minVal, float& maxVal,
                                   const Array<Complex>& array) const {
  setNaN(minVal);
  setNaN(maxVal);
  bool deleteIt;
  const Complex* data = array.getStorage(deleteIt);
  const int64_t nr = array.nelements();
  bool firstTime = true;
  for (int64_t i = 0; i < nr; i++) {
    if (isFinite(data[i].real()) && isFinite(data[i].imag())) {
      float tmp = data[i].real();
      if (firstTime) {
        minVal = tmp;
        maxVal = tmp;
        firstTime = false;
      }
      if (tmp < minVal) {
        minVal = tmp;
      } else if (tmp > maxVal) {
        maxVal = tmp;
      }
      tmp = data[i].imag();
      if (tmp != 0) {
        if (tmp < minVal) {
          minVal = tmp;
        } else if (tmp > maxVal) {
          maxVal = tmp;
        }
      }
    }
  }
  array.freeStorage(data, deleteIt);
}

// Scale/offset an array for get.
void CompressComplexSD::scaleOnGet(float scale, float offset, Array<Complex>& array,
                                   const Array<int>& target) {
  float fullScale = scale / 32768;
  float imagScale = scale * 2;
  bool deleteIn, deleteOut;
  Complex* out = array.getStorage(deleteOut);
  const int* in = target.getStorage(deleteIn);
  const int64_t nr = array.nelements();
  for (int64_t i = 0; i < nr; i++) {
    int inval = in[i];
    if (inval % 2 == 0) {
      inval >>= 1;
      out[i] = Complex(inval * fullScale + offset, 0);
    } else {
      int r = inval / 65536;
      if (r == -32768) {
        setNaN(out[i]);
      } else {
        int im = inval - r * 65536;
        if (im < -32768) {
          r -= 1;
          im += 65536;
        } else if (im >= 32768) {
          r += 1;
          im -= 65536;
        }
        im >>= 1;
        out[i] = Complex(r * scale + offset, im * imagScale + offset);
      }
    }
  }
  target.freeStorage(in, deleteIn);
  array.putStorage(out, deleteOut);
}

// Scale/offset an array for put.
void CompressComplexSD::scaleOnPut(float scale, float offset, const Array<Complex>& array,
                                   Array<int>& target) {
  float fullScale = scale / 32768;
  float imagScale = scale * 2;
  bool deleteIn, deleteOut;
  const Complex* in = array.getStorage(deleteIn);
  int* out = target.getStorage(deleteOut);
  const int64_t nr = array.nelements();
  for (int64_t i = 0; i < nr; i++) {
    if (!isFinite(in[i].real()) || !isFinite(in[i].imag())) {
      out[i] = -32768 * 65536;
    } else if (in[i].imag() == 0) {
      // Imaginary part =0, so scale real part with 15 bits extra
      int s;
      float tmp = (in[i].real() - offset) / fullScale;
      if (tmp < 0) {
        double f = ceil(tmp - 0.5);
        s = static_cast<int>(std::max(f, -32768. * 32768));
      } else {
        double f = floor(tmp + 0.5);
        s = static_cast<int>(std::min(f, 32768. * 32768 - 1));
      }
      // Shift 1 bit to left and make last bit 0 indicating that imag==0.
      out[i] = s << 1;
    } else {
      // There is an imaginary part, so scale both parts.
      short s;
      float tmp = (in[i].real() - offset) / scale;
      if (tmp < 0) {
        float f = ceil(tmp - 0.5);
        if (f < -32767) {
          s = -32767;
        } else {
          s = short(f);
        }
      } else {
        float f = floor(tmp + 0.5);
        if (f > 32767) {
          s = 32767;
        } else {
          s = short(f);
        }
      }
      int r = int(s) * 65536;
      // Scale imaginary with 1 bit less.
      tmp = (in[i].imag() - offset) / imagScale;
      if (tmp < 0) {
        float f = ceil(tmp - 0.5);
        if (f < -16384) {
          s = -16384;
        } else {
          s = short(f);
        }
      } else {
        float f = floor(tmp + 0.5);
        if (f > 16383) {
          s = 16383;
        } else {
          s = short(f);
        }
      }
      // Shift 1 bit to left; last bit is 1 indicating that imag!=0.
      s <<= 1;
      out[i] = r + s + 1;
    }
  }
  array.freeStorage(in, deleteIn);
  target.putStorage(out, deleteOut);
}

}  // namespace casacore
