// # Adios2StManColumn.cc: The Column of the ADIOS2 Storage Manager
// # Copyright (C) 2018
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

#include "Adios2StManColumn.h"

#include <string>

namespace casacore {

Adios2StManCache::Adios2StManCache(std::vector<BlockRange> blocks, std::size_t budgetBytes): 
  itsBlocks(std::move(blocks)), itsBudgetBytes(budgetBytes) {
    // sort and check the table here
    std::sort(itsBlocks.begin(), itsBlocks.end(), [](const BlockRange &a, const BlockRange &b) {
      return a.start < b.start;
    });
    // Do some basic checks on the blocks to ensure they are valid and non-overlapping
    for (std::size_t i = 0; i < itsBlocks.size(); ++i) {
      if(itsBlocks[i].rows == 0) {
        std::cerr << "Warning: Block " << i << " has zero rows. Cache can't be used." << std::endl;
        itsBlocks.clear();
        break;
      }
      if (itsBlocks[i].start > itsBlocks[i].start + itsBlocks[i].rows) {
        std::cerr << "Warning: Block " << i << " has an invalid range. Cache can't be used." << std::endl;
        itsBlocks.clear();
        break;
      }
      if (i > 0 && itsBlocks[i].start < itsBlocks[i - 1].start + itsBlocks[i - 1].rows) {
        std::cerr << "Warning: Block " << i << " overlaps with the previous block. Cache can't be used." << std::endl;
        itsBlocks.clear();
        break;
      }
    }
    itsCache = {};
    std::cout << "Adios2StManCache initialized with " << itsBlocks.size() << " blocks and budget of "
              << itsBudgetBytes << " bytes." << std::endl;
}

BlockRange Adios2StManCache::getBlock(rownr_t rownr) const {
  if (this->itsLastBlock.rows != 0 && rownr >= this->itsLastBlock.start && rownr < this->itsLastBlock.start + this->itsLastBlock.rows) {
    return this->itsLastBlock;
  }
  for (const auto &block : itsBlocks) {
    if (rownr >= block.start && rownr < block.start + block.rows) {
      return block;
    }
  }
  return {0, 0}; // Not found
}

bool Adios2StManCache::readFromCache(rownr_t rownr, ArrayBase &data) {
  BlockRange itsBlock = this->getBlock(rownr);
  if (itsBlock.rows == 0) {
    return false; // Not found in any block
  }
  this->itsLastBlock = itsBlock; // Cache the last block for faster lookups
  auto block = this->itsCache.find(itsBlock.start);
  if (block != this->itsCache.end()) {
    // Cache hit
    bool deleteIt;
    const std::size_t rowBytes = block->second.data.size() / itsBlock.rows;
    void *dataPtr = data.getVStorage(deleteIt);
    std::memcpy(dataPtr, block->second.data.data() + (rownr - itsBlock.start) * rowBytes, rowBytes);
    block->second.used = ++this->itsTick; // Update usage for LRU
    data.putVStorage(dataPtr, deleteIt);
    return true;
  }
  return false;
}

void Adios2StManCache::evictLRU() {
  if (itsCache.empty()) {
    return;
  }
  auto lru = std::min_element(itsCache.begin(), itsCache.end(),
                              [](const auto &a, const auto &b) { return a.second.used < b.second.used; });
  if (lru != itsCache.end()) {
    this->currentCacheSize -= lru->second.data.size();
    itsCache.erase(lru);
  }
}

void Adios2StManCache::writeToCache(rownr_t rownr, std::vector<char> &&chunk) {
  // Evict least recently used items if necessary
  while (!itsCache.empty() && currentCacheSize + chunk.size() > itsBudgetBytes){
    if (chunk.size() > itsBudgetBytes && !itsWarnedOversize) {
      itsWarnedOversize = true;
      std::cerr << "Warning: a block of " << chunk.size() << " bytes is larger than the cache budget of "
              << itsBudgetBytes << " bytes, so only one block is cached at a time. Raise "
              << "table.adios2.maxcachesizemb (in MiB) in a casarc file, or call "
              << "setMaximumCacheSize, to cache more." << std::endl;
    }
    this->evictLRU();
  }

  // Insert the new chunk into the cache
  CacheValue value{std::move(chunk), ++this->itsTick};
  this->currentCacheSize += value.data.size();
  const rownr_t blockStart = this->getBlock(rownr).start;
  this->itsCache[blockStart] = std::move(value);
}

Adios2StManColumn::Adios2StManColumn(Adios2StMan::impl *aParent, int aDataType,
                                     std::string aColName, std::shared_ptr<adios2::IO> aAdiosIO)
    : StManColumnBase(aDataType),
      itsStManPtr(aParent),
      itsColumnName(aColName),
      itsAdiosIO(aAdiosIO) {}

std::string Adios2StManColumn::getColumnName() { return itsColumnName; }

void Adios2StManColumn::setShapeColumn(const IPosition &aShape) {
  isShapeFixed = true;
  itsCasaShape = aShape;
  itsAdiosShape.resize(aShape.size() + 1);
  itsAdiosStart.resize(aShape.size() + 1);
  itsAdiosCount.resize(aShape.size() + 1);
  for (size_t i = 0; i < aShape.size(); ++i) {
    itsAdiosShape[i + 1] = aShape[aShape.size() - i - 1];
    itsAdiosCount[i + 1] = aShape[aShape.size() - i - 1];
    itsAdiosStart[i + 1] = 0;
  }
}

IPosition Adios2StManColumn::shape(rownr_t aRowNr) {
  if (isShapeFixed) {
    return itsCasaShape;
  } else {
    auto shape = itsCasaShapes.find(aRowNr);
    if (shape != itsCasaShapes.end()) {
      return shape->second;
    } else {
      return IPosition();
    }
  }
}

bool Adios2StManColumn::canChangeShape() const { return !isShapeFixed; }

void Adios2StManColumn::setShape(rownr_t aRowNr, const IPosition &aShape) {
  itsCasaShapes[aRowNr] = aShape;
}

void Adios2StManColumn::scalarToSelection(rownr_t rownr) {
  itsAdiosStart[0] = rownr;
  itsAdiosCount[0] = 1;
}

void Adios2StManColumn::scalarColumnVToSelection() {
  itsAdiosStart[0] = 0;
  itsAdiosCount[0] = itsStManPtr->getNrRows();
}

void Adios2StManColumn::arrayVToSelection(rownr_t rownr) {
  if (isShapeFixed) {
    itsAdiosStart[0] = rownr;
    itsAdiosCount[0] = 1;
    for (size_t i = 1; i < itsAdiosShape.size(); ++i) {
      itsAdiosStart[i] = 0;
      itsAdiosCount[i] = itsAdiosShape[i];
    }
  } else {
    auto casaShape = itsCasaShapes.find(rownr);
    if (casaShape != itsCasaShapes.end()) {
      itsAdiosShape.resize(casaShape->second.size() + 1);
      itsAdiosStart.resize(casaShape->second.size() + 1);
      itsAdiosCount.resize(casaShape->second.size() + 1);
      itsAdiosStart[0] = rownr;
      itsAdiosCount[0] = 1;
      for (size_t i = 0; i < casaShape->second.size(); ++i) {
        itsAdiosShape[i + 1] = casaShape->second[casaShape->second.size() - i - 1];
        itsAdiosCount[i + 1] = casaShape->second[casaShape->second.size() - i - 1];
        itsAdiosStart[i + 1] = 0;
      }
    } else {
      cerr << "Shape of Row " << rownr << " has not been set" << endl;
    }
  }
}

void Adios2StManColumn::chunkToSelection(rownr_t rownr, rownr_t nRows) {
  if (!isShapeFixed) {
    throw std::runtime_error("chunkToSelection requires fixed shape");
  }
  itsAdiosStart[0] = rownr;
  itsAdiosCount[0] = nRows;
  for (size_t i = 1; i < itsAdiosShape.size(); ++i) {
    itsAdiosStart[i] = 0;
    itsAdiosCount[i] = itsAdiosShape[i];
  }
}

void Adios2StManColumn::arrayColumnVToSelection() {
  itsAdiosStart[0] = 0;
  itsAdiosCount[0] = itsStManPtr->getNrRows();
  for (size_t i = 1; i < itsAdiosShape.size(); ++i) {
    itsAdiosStart[i] = 0;
    itsAdiosCount[i] = itsAdiosShape[i];
  }
}

void Adios2StManColumn::scalarColumnCellsVToSelection(const RefRows &rows) {
  RefRowsSliceIter iter(rows);
  auto row_start = iter.sliceStart();
  auto row_end = iter.sliceEnd();
  iter.next();
  if (!iter.pastEnd()) {
    throw std::runtime_error(
        "Adios2StManColumn::scalarColumnCellsVToSelection supports single slices");
  }
  itsAdiosStart[0] = row_start;
  itsAdiosCount[0] = row_end - row_start + 1;
  for (size_t i = 1; i < itsAdiosShape.size(); ++i) {
    itsAdiosStart[i] = 0;
    itsAdiosCount[i] = itsAdiosShape[i];
  }
}

void Adios2StManColumn::sliceVToSelection(rownr_t rownr, const Slicer &ns) {
  columnSliceCellsVToSelection(rownr, 1, ns);
}

void Adios2StManColumn::columnSliceVToSelection(const Slicer &ns) {
  columnSliceCellsVToSelection(0, itsStManPtr->getNrRows(), ns);
}

void Adios2StManColumn::columnSliceCellsVToSelection(const RefRows &rows, const Slicer &ns) {
  RefRowsSliceIter iter(rows);
  auto row_start = iter.sliceStart();
  auto row_end = iter.sliceEnd();
  iter.next();
  if (!iter.pastEnd()) {
    throw std::runtime_error(
        "Adios2StManColumn::columnSliceCellsVToSelection supports single slices");
  }
  columnSliceCellsVToSelection(row_start, row_end - row_start + 1, ns);
}

void Adios2StManColumn::columnSliceCellsVToSelection(rownr_t row_start, rownr_t row_count,
                                                     const Slicer &ns) {
  itsAdiosStart[0] = row_start;
  itsAdiosCount[0] = row_count;
  for (size_t i = 1; i < itsAdiosShape.size(); ++i) {
    itsAdiosStart[i] = ns.start()(ns.ndim() - i);
    itsAdiosCount[i] = ns.length()(ns.ndim() - i);
  }
}

void Adios2StManColumn::putArrayV(rownr_t rownr, const ArrayBase &data) {
  arrayVToSelection(rownr);
  toAdios(&data);
}

void Adios2StManColumn::getArrayV(rownr_t rownr, ArrayBase &data) {
  if (!isShapeFixed) {
    arrayVToSelection(rownr);
    fromAdios(&data);
    return;
  }
  if (Adios2StManColumn::itsCache == nullptr) {
    const std::vector<BlockRange> blocks = getBlocks();
    // 100MB budget is the default, but can be overridden by the aipsrc key table.adios2.maxcachesizemb
    const std::size_t budgetBytes = itsStManPtr->cacheBudgetBytes();
    Adios2StManColumn::itsCache = std::make_unique<Adios2StManCache>(blocks, budgetBytes);
  }
  // Do a cache lookup first, if not found, read the chunk from ADIOS2 and store it in the cache
  if (itsCache->readFromCache(rownr, data)) {
    return;
  }
  const BlockRange block = itsCache->getBlock(rownr);
  if (block.rows != 0) {
    const size_t cellElems = itsCasaShape.product();
    // elemSize() gets the size of the data type in bytes
    std::vector<char> chunk(block.rows * cellElems * elemSize());
    chunkToSelection(block.start, block.rows);
    fromAdios(static_cast<void *>(chunk.data()), 0);
    itsCache->writeToCache(rownr, std::move(chunk));
    if (itsCache->readFromCache(rownr, data)) {
      return;
    }
    std::cerr << "Adios2StManColumn::getArrayV: Failed to read from cache after writing." << std::endl;
  }
  // If all else fails, fall back to reading directly from ADIOS2.
  // Will read the entire chunk from ADIOS2, but will not store it in the cache.
  arrayVToSelection(rownr);
  fromAdios(&data);
}

void Adios2StManColumn::putScalar(rownr_t rownr, const void *dataPtr) {
  scalarToSelection(rownr);
  toAdios(dataPtr);
}

void Adios2StManColumn::getScalar(rownr_t rownr, void *data) {
  scalarToSelection(rownr);
  fromAdios(data);
}

void Adios2StManColumn::putScalarColumnV(const ArrayBase &data) {
  scalarColumnVToSelection();
  toAdios(&data);
}

void Adios2StManColumn::getScalarColumnV(ArrayBase &data) {
  scalarColumnVToSelection();
  fromAdios(&data);
}

void Adios2StManColumn::getScalarColumnCellsV(const RefRows &rownrs, ArrayBase &data) {
  scalarColumnCellsVToSelection(rownrs);
  fromAdios(&data);
}

void Adios2StManColumn::putScalarColumnCellsV(const RefRows &rownrs, const ArrayBase &data) {
  scalarColumnCellsVToSelection(rownrs);
  toAdios(&data);
}

Adios2StManColumn::ArrayColumnCellsVIter::ArrayColumnCellsVIter(Adios2StManColumn &column,
                                                                const RefRows &rownrs)
    : itsColumn(column), itsRowsSliceIter(rownrs) {
  column.itsAdiosStart[0] = 0;
  column.itsAdiosCount[0] = 0;
  for (size_t i = 1; i < column.itsAdiosShape.size(); ++i) {
    column.itsAdiosStart[i] = 0;
    column.itsAdiosCount[i] = column.itsAdiosShape[i];
  }
}

bool Adios2StManColumn::ArrayColumnCellsVIter::finished() const {
  return itsRowsSliceIter.pastEnd();
}

std::size_t Adios2StManColumn::ArrayColumnCellsVIter::next_offset() {
  if (itsRowsSliceIter.pastEnd()) {
    throw std::runtime_error("Adios2StManColumn::ArrayColumnCellsViter");
  }
  // adjust user offset _before_ we adjust itsAdiosCount in the column
  itsOffset += itsColumn.itsAdiosCount[0] * itsColumn.itsCasaShape.product();
  auto row_start = itsRowsSliceIter.sliceStart();
  auto row_end = itsRowsSliceIter.sliceEnd();
  itsColumn.itsAdiosStart[0] = row_start;
  itsColumn.itsAdiosCount[0] = row_end - row_start + 1;
  itsRowsSliceIter.next();
  return itsOffset;
}

void Adios2StManColumn::putArrayColumnCellsV(const RefRows &rownrs, const ArrayBase &data) {
  bool deleteIt;
  const void *dataPtr = data.getVStorage(deleteIt);
  ArrayColumnCellsVIter iter(*this, rownrs);
  while (!iter.finished()) {
    toAdios(dataPtr, iter.next_offset());
  }
  data.freeVStorage(dataPtr, deleteIt);
}

void Adios2StManColumn::getArrayColumnCellsV(const RefRows &rownrs, ArrayBase &data) {
  bool deleteIt;
  void *dataPtr = data.getVStorage(deleteIt);
  ArrayColumnCellsVIter iter(*this, rownrs);
  while (!iter.finished()) {
    fromAdios(dataPtr, iter.next_offset());
  }
  data.putVStorage(dataPtr, deleteIt);
}

void Adios2StManColumn::getSliceV(rownr_t aRowNr, const Slicer &ns, ArrayBase &data) {
  sliceVToSelection(aRowNr, ns);
  fromAdios(&data);
}

void Adios2StManColumn::putSliceV(rownr_t aRowNr, const Slicer &ns, const ArrayBase &data) {
  sliceVToSelection(aRowNr, ns);
  toAdios(&data);
}

void Adios2StManColumn::getArrayColumnV(ArrayBase &data) {
  arrayColumnVToSelection();
  fromAdios(&data);
}

void Adios2StManColumn::putArrayColumnV(const ArrayBase &data) {
  arrayColumnVToSelection();
  toAdios(&data);
}

void Adios2StManColumn::putColumnSliceV(const Slicer &ns, const ArrayBase &data) {
  columnSliceVToSelection(ns);
  toAdios(&data);
}

void Adios2StManColumn::getColumnSliceV(const Slicer &ns, ArrayBase &data) {
  columnSliceVToSelection(ns);
  fromAdios(&data);
}

void Adios2StManColumn::getColumnSliceCellsV(const RefRows &rownrs, const Slicer &slicer,
                                             ArrayBase &data) {
  columnSliceCellsVToSelection(rownrs, slicer);
  fromAdios(&data);
}

void Adios2StManColumn::putColumnSliceCellsV(const RefRows &rownrs, const Slicer &slicer,
                                             const ArrayBase &data) {
  columnSliceCellsVToSelection(rownrs, slicer);
  toAdios(&data);
}

void Adios2StManColumn::putBool(rownr_t rownr, const bool *dataPtr) { putScalar(rownr, dataPtr); }

void Adios2StManColumn::getBool(rownr_t rownr, bool *dataPtr) { getScalar(rownr, dataPtr); }

void Adios2StManColumn::putuChar(rownr_t rownr, const unsigned char *dataPtr) {
  putScalar(rownr, dataPtr);
}

void Adios2StManColumn::getuChar(rownr_t rownr, unsigned char *dataPtr) {
  getScalar(rownr, dataPtr);
}

void Adios2StManColumn::putShort(rownr_t rownr, const short *dataPtr) { putScalar(rownr, dataPtr); }

void Adios2StManColumn::getShort(rownr_t rownr, short *dataPtr) { getScalar(rownr, dataPtr); }

void Adios2StManColumn::putuShort(rownr_t rownr, const unsigned short *dataPtr) {
  putScalar(rownr, dataPtr);
}

void Adios2StManColumn::getuShort(rownr_t rownr, unsigned short *dataPtr) {
  getScalar(rownr, dataPtr);
}

void Adios2StManColumn::putInt(rownr_t rownr, const int *dataPtr) { putScalar(rownr, dataPtr); }

void Adios2StManColumn::getInt(rownr_t rownr, int *dataPtr) { getScalar(rownr, dataPtr); }

void Adios2StManColumn::putuInt(rownr_t rownr, const unsigned int *dataPtr) {
  putScalar(rownr, dataPtr);
}

void Adios2StManColumn::getuInt(rownr_t rownr, unsigned int *dataPtr) { getScalar(rownr, dataPtr); }

void Adios2StManColumn::putfloat(rownr_t rownr, const float *dataPtr) { putScalar(rownr, dataPtr); }

void Adios2StManColumn::getfloat(rownr_t rownr, float *dataPtr) { getScalar(rownr, dataPtr); }

void Adios2StManColumn::putdouble(rownr_t rownr, const double *dataPtr) {
  putScalar(rownr, dataPtr);
}

void Adios2StManColumn::getdouble(rownr_t rownr, double *dataPtr) { getScalar(rownr, dataPtr); }

void Adios2StManColumn::putComplex(rownr_t rownr, const Complex *dataPtr) {
  putScalar(rownr, dataPtr);
}

void Adios2StManColumn::getComplex(rownr_t rownr, Complex *dataPtr) { getScalar(rownr, dataPtr); }

void Adios2StManColumn::putDComplex(rownr_t rownr, const DComplex *dataPtr) {
  putScalar(rownr, dataPtr);
}

void Adios2StManColumn::getDComplex(rownr_t rownr, DComplex *dataPtr) { getScalar(rownr, dataPtr); }

void Adios2StManColumn::putInt64(rownr_t rownr, const int64_t *dataPtr) {
  putScalar(rownr, dataPtr);
}

void Adios2StManColumn::getInt64(rownr_t rownr, int64_t *dataPtr) { getScalar(rownr, dataPtr); }

// string

template <>
void Adios2StManColumnT<std::string>::create(std::shared_ptr<adios2::Engine> aAdiosEngine,
                                             char /*aOpenMode*/) {
  itsAdiosEngine = aAdiosEngine;
}

void Adios2StManColumn::putString(rownr_t rownr, const std::string *dataPtr) {
  std::string variableName = itsColumnName + std::to_string(rownr);
  adios2::Variable<std::string> v = itsAdiosIO->InquireVariable<std::string>(variableName);
  if (!v) {
    v = itsAdiosIO->DefineVariable<std::string>(variableName);
  }
  itsAdiosEngine->Put(v, reinterpret_cast<const std::string *>(dataPtr), adios2::Mode::Sync);
}

void Adios2StManColumn::getString(rownr_t rownr, std::string *dataPtr) {
  std::string variableName = itsColumnName + std::to_string(rownr);
  adios2::Variable<std::string> v = itsAdiosIO->InquireVariable<std::string>(variableName);
  if (v) {
    itsAdiosEngine->Get(v, reinterpret_cast<std::string *>(dataPtr), adios2::Mode::Sync);
  }
}

void Adios2StManColumnString::putArrayV(rownr_t rownr, const ArrayBase &data) {
  std::string combined;
  bool deleteIt;
  auto *arrayPtr = reinterpret_cast<const Array<std::string> *>(&data);
  const std::string *dataPtr = arrayPtr->getStorage(deleteIt);
  for (auto &i : *arrayPtr) {
    combined = combined + i + itsStringArrayBarrier;
  }
  arrayPtr->freeStorage(dataPtr, deleteIt);
  putString(rownr, &combined);
}

void Adios2StManColumnString::getArrayV(rownr_t rownr, ArrayBase &data) {
  std::string combined;
  getString(rownr, &combined);
  bool deleteIt;
  auto *arrayPtr = reinterpret_cast<Array<std::string> *>(&data);
  std::string *dataPtr = arrayPtr->getStorage(deleteIt);
  size_t pos = 0;
  for (auto &i : *arrayPtr) {
    size_t found = combined.find(itsStringArrayBarrier, pos);
    if (found != std::string::npos) {
      i = combined.substr(pos, found - pos);
      pos = found + itsStringArrayBarrier.length();
    }
  }
  arrayPtr->putStorage(dataPtr, deleteIt);
}

void Adios2StManColumnString::getSliceV(rownr_t /*aRowNr*/, const Slicer & /*ns*/,
                                        ArrayBase & /*data*/) {
  throw std::runtime_error("Not implemented yet");
}

void Adios2StManColumnString::putSliceV(rownr_t /*aRowNr*/, const Slicer & /*ns*/,
                                        const ArrayBase & /*data*/) {
  throw std::runtime_error("Not implemented yet");
}

void Adios2StManColumnString::getColumnSliceV(const Slicer & /*ns*/, ArrayBase & /*data*/) {
  throw std::runtime_error("Not implemented yet");
}

void Adios2StManColumnString::putColumnSliceV(const Slicer & /*ns*/, const ArrayBase & /*data*/) {
  throw std::runtime_error("Not implemented yet");
}

void Adios2StManColumnString::getColumnSliceCellsV(const RefRows & /*rownrs*/,
                                                   const Slicer & /*slicer*/,
                                                   ArrayBase & /*data*/) {
  throw std::runtime_error("Not implemented yet");
}

void Adios2StManColumnString::putColumnSliceCellsV(const RefRows & /*rownrs*/,
                                                   const Slicer & /*slicer*/,
                                                   const ArrayBase & /*data*/) {
  throw std::runtime_error("Not implemented yet");
}

}  // namespace casacore
