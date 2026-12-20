// # tAdios2StManCache.cc: Test program for the block cache in the ADIOS2 storage manager
// # Copyright (C) 2018
// # Associated Universities, Inc. Washington DC, USA.
// #
// # This program is free software; you can redistribute it and/or modify it
// # under the terms of the GNU General Public License as published by the Free
// # Software Foundation; either version 2 of the License, or (at your option)
// # any later version.
// #
// # This program is distributed in the hope that it will be useful, but WITHOUT
// # ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or
// # FITNESS FOR A PARTICULAR PURPOSE.  See the GNU General Public License for
// # more details.
// #
// # You should have received a copy of the GNU General Public License along
// # with this program; if not, write to the Free Software Foundation, Inc.,
// # 675 Massachusetts Ave, Cambridge, MA 02139, USA.
// #
// # Correspondence concerning AIPS++ should be addressed as follows:
// #        Internet email: casa-feedback@nrao.edu.
// #        Postal address: AIPS++ Project Office
// #                        National Radio Astronomy Observatory
// #                        520 Edgemont Road
// #                        Charlottesville, VA 22903-2475 USA

// What this tests
// ---------------
// Adios2StManColumn::getArrayV reads one row at a time. For a fixed-shape column it
// reads the WHOLE block containing the row from ADIOS once, keeps the decoded block in
// Adios2StManCache and serves the other rows of that block from memory.
//
// A "block" is the rows written by one ADIOS Put. Writing with putColumnCells gives one
// Put (so one block) per call, which lets these tests choose the block size. The older
// test, tAdios2StMan, writes one row per Put, so all its blocks have one row.
//
// Every value is computed from its row number (see Expected), so nothing has to be
// stored to know what a read should return.
//
// The tests read with get(row), the call WSClean makes, and compare with Expected.
// They cannot see whether a row came from the cache or from ADIOS: they check that the
// values are right whichever way the row was served.

#include <casacore/casa/Arrays/Array.h>
#include <casacore/casa/Arrays/IPosition.h>
#include <casacore/casa/Utilities/Assert.h>
#include <casacore/tables/DataMan/Adios2StMan.h>
#include <casacore/tables/Tables/ArrColDesc.h>
#include <casacore/tables/Tables/ArrayColumn.h>
#include <casacore/tables/Tables/RefRows.h>
#include <casacore/tables/Tables/SetupNewTab.h>
#include <casacore/tables/Tables/Table.h>
#include <casacore/tables/Tables/TableDesc.h>
#include <casacore/casa/namespace.h>

#include <algorithm>
#include <iostream>
#include <string>

// Element j of the cell in row `row`. Floats hold whole numbers up to 16,777,216 exactly,
// so reads can be compared with ==.
static float Expected(rownr_t row, size_t j) {
  return static_cast<float>(row) * 1000.0f + static_cast<float>(j);
}

// Makes a table with one fixed-shape float array column, "DATA", stored by Adios2StMan.
static Table MakeTable(const std::string &name, rownr_t rows, const IPosition &cell) {
  TableDesc td("", "1", TableDesc::Scratch);
  td.addColumn(ArrayColumnDesc<float>("DATA", cell, ColumnDesc::FixedShape));
  SetupNewTable newtab(name, td, Table::New);
#ifdef HAVE_MPI
  Adios2StMan stman(MPI_COMM_WORLD);
  newtab.bindAll(stman);
  return Table(MPI_COMM_WORLD, newtab, rows);
#else
  Adios2StMan stman;
  newtab.bindAll(stman);
  return Table(newtab, rows);
#endif  // HAVE_MPI
}

// Writes rows [0, rows) with one putColumnCells call (one ADIOS Put, so one block) per
// `block` rows. The last block is shorter if `block` does not divide `rows`.
static void WriteBlocks(Table &tab, rownr_t rows, rownr_t block, const IPosition &cell) {
  ArrayColumn<float> col(tab, "DATA");
  const size_t cellElems = cell.product();
  for (rownr_t first = 0; first < rows; first += block) {
    const rownr_t count = std::min(block, rows - first);
    // putColumnCells wants the cell shape plus one more axis: the number of rows.
    IPosition shape = cell;
    shape.append(IPosition(1, count));
    Array<float> data(shape);
    float *p = data.data();  // the first axis varies fastest, the row axis slowest
    for (rownr_t r = 0; r < count; ++r) {
      for (size_t j = 0; j < cellElems; ++j) {
        p[r * cellElems + j] = Expected(first + r, j);
      }
    }
    col.putColumnCells(RefRows(first, first + count - 1), data);
  }
}

// Reads one row with get(), the call WSClean makes, and checks every element.
static void CheckRow(ArrayColumn<float> &col, rownr_t row, const IPosition &cell) {
  const Array<float> got = col.get(row);
  AlwaysAssertExit(got.shape() == cell);
  const size_t cellElems = cell.product();
  for (size_t j = 0; j < cellElems; ++j) {
    const float want = Expected(row, j);
    if (got.data()[j] != want) {
      std::cerr << "row " << row << ", element " << j << ": read " << got.data()[j]
                << ", expected " << want << std::endl;
      AlwaysAssertExit(false);
    }
  }
}

// 1. Write in blocks of `block` rows, reopen the table, read every row in order.
//    The first row of each block is read from ADIOS and stored; the other rows of the
//    block should then come from the stored block, at the right offset within it.
static void TestSequential(const std::string &name, rownr_t rows, rownr_t block,
                           const IPosition &cell) {
  std::cout << "TestSequential: " << rows << " rows, blocks of " << block << std::endl;
  {
    Table tab = MakeTable(name, rows, cell);
    WriteBlocks(tab, rows, block, cell);
  }  // closing the table finishes the file
  Table tab(name);  // a fresh open, so a fresh cache
  ArrayColumn<float> col(tab, "DATA");
  for (rownr_t r = 0; r < rows; ++r) {
    CheckRow(col, r, cell);
  }
}

// 2. Read an existing table in a jumping order, so that each read lands in a different
//    block from the last, then read every row again backwards.
//    row = (i * 7) mod rows visits every row once when 7 and `rows` have no common factor.
static void TestShuffled(const std::string &name, rownr_t rows, const IPosition &cell) {
  std::cout << "TestShuffled: " << name << std::endl;
  AlwaysAssertExit(rows % 7 != 0);
  Table tab(name);
  ArrayColumn<float> col(tab, "DATA");
  for (rownr_t i = 0; i < rows; ++i) {
    CheckRow(col, (i * 7) % rows, cell);
  }
  for (rownr_t i = rows; i-- > 0;) {
    CheckRow(col, i, cell);
  }
}

// 3. The table has `total` rows but only the first `written` were put, so the last rows
//    are in no block. getArrayV reads those with the original single-row read. ADIOS does
//    not say what they contain, so only check that reading them works, and that the rows
//    that were written are still right before and after.
static void TestUnwrittenRows(const std::string &name, rownr_t written, rownr_t total,
                              const IPosition &cell) {
  std::cout << "TestUnwrittenRows: " << written << " of " << total << " rows written" << std::endl;
  {
    Table tab = MakeTable(name, total, cell);
    WriteBlocks(tab, written, 10, cell);
  }
  Table tab(name);
  ArrayColumn<float> col(tab, "DATA");
  for (rownr_t r = 0; r < written; ++r) {
    CheckRow(col, r, cell);
  }
  for (rownr_t r = written; r < total; ++r) {
    const Array<float> got = col.get(r);
    AlwaysAssertExit(got.shape() == cell);
  }
  for (rownr_t r = written; r-- > 0;) {
    CheckRow(col, r, cell);
  }
}

// 4. (heavy, only runs with the argument "evict") The cache budget is 100 MB (a constant
//    in getArrayV). Three blocks of 40 MB do not fit, so reading the third must evict
//    one. This writes about 120 MB. The test cannot see which block was evicted: it checks
//    that rows are still right after blocks are evicted and loaded again. What should
//    happen, by least recently used:
//      rows 0-29 in order:  blocks 0, 1, 2 are loaded; loading 2 evicts 0
//      row 15 (block 1):    already cached
//      row 0 (block 0):     loaded again; evicts block 2 (block 1 was used more recently)
//      row 25 (block 2):    loaded again; evicts block 1
static void TestEviction(const std::string &name) {
  std::cout << "TestEviction: about 120 MB" << std::endl;
  const IPosition cell(2, 1024, 1024);  // 4 MB per row
  const rownr_t rows = 30, block = 10;  // 3 blocks of 40 MB
  {
    Table tab = MakeTable(name, rows, cell);
    WriteBlocks(tab, rows, block, cell);
  }
  Table tab(name);
  ArrayColumn<float> col(tab, "DATA");
  for (rownr_t r = 0; r < rows; ++r) {
    CheckRow(col, r, cell);
  }
  CheckRow(col, 15, cell);
  CheckRow(col, 0, cell);
  CheckRow(col, 25, cell);
}

// 5. A small budget set with setMaximumCacheSize. A row is 1 MiB and a block is 2 rows
//    (2 MiB), so a 3 MiB budget holds one block: loading each new block evicts the last.
//    The test cannot see the evictions; it checks that every row is still right after
//    blocks have been evicted and loaded again. The "initialized" line the cache prints
//    shows the budget that was used (3145728 bytes).
static void TestSmallBudget(const std::string &name) {
  std::cout << "TestSmallBudget: 3 MiB budget, blocks of 2 MiB" << std::endl;
  const IPosition cell(2, 512, 512);
  const rownr_t rows = 6, block = 2;
  {
    Table tab = MakeTable(name, rows, cell);
    WriteBlocks(tab, rows, block, cell);
  }
  Table tab(name);
  TableColumn limit(tab, "DATA");
  limit.setMaximumCacheSize(3);  // in MiB; must come before the first read
  ArrayColumn<float> col(tab, "DATA");
  for (rownr_t r = 0; r < rows; ++r) {
    CheckRow(col, r, cell);  // blocks 0, 1, 2 in turn
  }
  CheckRow(col, 1, cell);  // block 0 again: it was evicted, so it is loaded again
  CheckRow(col, 4, cell);  // block 2 again
  CheckRow(col, 3, cell);  // block 1 again
}

// 6. A budget of 0 means "no explicit limit": the cache may use up to a quarter of the
//    machine's memory, as in the tiled manager. Check that reads are still right. The
//    "initialized" line shows the budget, which should be about MemTotal / 4.
static void TestZeroBudget(const std::string &name, rownr_t rows, const IPosition &cell) {
  std::cout << "TestZeroBudget: no explicit limit" << std::endl;
  Table tab(name);
  TableColumn limit(tab, "DATA");
  limit.setMaximumCacheSize(0);  // in MiB; must come before the first read
  ArrayColumn<float> col(tab, "DATA");
  for (rownr_t r = 0; r < rows; ++r) {
    CheckRow(col, r, cell);
  }
}

int main(int argc, char **argv) {
#ifdef HAVE_MPI
  MPI_Init(&argc, &argv);
#endif

  const IPosition cell(2, 5, 6);  // 30 floats per row
  const rownr_t rows = 60;

  // Blocks of 10 rows (divides 60) and of 7 rows (leaves a short last block of 4).
  TestSequential("cache_blocks10.table", rows, 10, cell);
  TestShuffled("cache_blocks10.table", rows, cell);
  TestSequential("cache_blocks7.table", rows, 7, cell);
  TestShuffled("cache_blocks7.table", rows, cell);
  TestUnwrittenRows("cache_unwritten.table", 50, 60, cell);
  TestSmallBudget("cache_smallbudget.table");
  TestZeroBudget("cache_blocks10.table", rows, cell);

  if (argc > 1 && std::string(argv[1]) == "evict") {
    TestEviction("cache_evict.table");
  }
  std::cout << "OK" << std::endl;

#ifdef HAVE_MPI
  MPI_Finalize();
#endif
  return 0;
}