// # tStandardStMan.cc: Test program for the StandardStMan storage manager
// # Copyright (C) 2000,2001,2003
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

#include <casacore/tables/Tables/TableDesc.h>
#include <casacore/tables/Tables/SetupNewTab.h>
#include <casacore/tables/Tables/Table.h>
#include <casacore/tables/Tables/TableRecord.h>
#include <casacore/tables/Tables/ScaRecordColDesc.h>
#include <casacore/tables/Tables/ScaColDesc.h>
#include <casacore/tables/Tables/ArrColDesc.h>
#include <casacore/tables/Tables/ScalarColumn.h>
#include <casacore/tables/Tables/ArrayColumn.h>
#include <casacore/tables/DataMan/StandardStMan.h>
#include <casacore/tables/DataMan/StandardStManAccessor.h>
#include <casacore/casa/BasicSL/Complex.h>
#include <casacore/casa/Arrays/Vector.h>
#include <casacore/casa/IO/ArrayIO.h>
#include <casacore/casa/Arrays/Cube.h>
#include <casacore/casa/Arrays/ArrayMath.h>
#include <casacore/casa/Arrays/ArrayLogical.h>
#include <casacore/casa/IO/ArrayIO.h>
#include <casacore/casa/OS/File.h>
#include <casacore/casa/IO/MultiFileBase.h>
#include <casacore/tables/Tables/StorageOption.h>
#include <casacore/casa/Utilities/Assert.h>
#include <casacore/casa/Exceptions/Error.h>
#include <casacore/casa/iostream.h>
#include <casacore/casa/sstream.h>

#include <casacore/casa/namespace.h>

#include <string>
// <summary>
// Test program for the StandardStMan storage manager
// </summary>

// This program tests the StandardStMan storage manager, especially the
// get and put functions.
// The results are written to stdout. The script executing this program,
// compares the results with the reference output file.

// (re) open and write a few rows
// aMode == 0  open new
// aMode == 1  reopen existing
void init(unsigned int aBucketSize, unsigned int aMode);

// reopen table, and throw away a row
void deleteRow(const unsigned int aRow);

// reopen table, and throw away a few rows
void deleteRows(const Vector<rownr_t>& aNrRows);

// delete a Column
void deleteColumn(const std::string aColumn);

// delete a column && put it back again
void deleteAndRestore();

// add aColumn
void addColumn(DataType aDataType);

// add a few direct arrays
void addDirectArrays();

// add an indirect string array
void addIndStringArray();

// add an indirect array
void addIndArray();

// show table info
void info(const Table aTable);

// put/putColumn cache test
void putColumnTest();

// Test writing and updating an indirect array.
void testInd() {
  cout << endl << "testInd ..." << endl;
  std::string tabName = "tStandardStMan_tmp.tabind";
  Array<int> arr1(IPosition(2, 3, 4));
  Array<int> arr2(IPosition(2, 3, 5));
  indgen(arr1);
  indgen(arr2);
  {
    TableDesc td;
    td.addColumn(ArrayColumnDesc<int>("col1"));
    SetupNewTable newt(tabName, td, Table::New);
    Table tab(newt, 2);
    ArrayColumn<int> col(tab, "col1");
    col.put(0, arr1);
    col.put(1, arr2);
    AlwaysAssertExit(allEQ(col(0), arr1));
    AlwaysAssertExit(allEQ(col(1), arr2));
  }
  File file(tabName + "/table.f0i");
  cout << "size " << file.size() << endl;
  // Write differently sized arrays.
  for (int i = 0; i < 4; ++i) {
    Table tab(tabName, Table::Update);
    ArrayColumn<int> col(tab, "col1");
    col.put(i % 2, arr2);
    col.put((i + 1) % 2, arr1);
    tab.flush();
    AlwaysAssertExit(allEQ(col((i + 1) % 2), arr1));
    AlwaysAssertExit(allEQ(col(i % 2), arr2));
    cout << "size " << file.size() << endl;
  }
}

void testInd2() {
  cout << endl << "testInd2 ..." << endl;
  std::string tabName = "tStandardStMan_tmp.tabind2";
  std::string colName = "Test";
  TableRecord rec;
  rec.define("j", "x");
  {
    // set up a new table
    TableDesc td;
    td.addColumn(ScalarRecordColumnDesc(colName));
    SetupNewTable newtab(tabName, td, Table::New);
    Table tab(newtab, TableLock::AutoLocking, 1, false);
    ScalarColumn<TableRecord> recCol;
    recCol.attach(tab, colName);
    recCol.put(0, rec);
    TableRecord rec1;
    recCol.get(0, rec1);
    cout << "nrow " << tab.nrow() << endl;
    cout << "rec1 " << rec1;
  }
  File file(tabName + "/table.f0i");
  cout << "size " << file.size() << endl;
  for (unsigned int i = 0; i < 4; ++i) {
    // overwrite the record with the identical record multiple times.
    Table tab(tabName, TableLock(TableLock::AutoLocking), Table::Update);
    ScalarColumn<TableRecord> recCol;
    recCol.attach(tab, colName);
    recCol.put(0, rec);
    TableRecord rec1;
    recCol.get(0, rec1);
    tab.flush();
    cout << "nrow " << tab.nrow() << endl;
    cout << "rec1 " << rec1;
    cout << "size " << file.size() << endl;
  }
}

// Check if the file holding indirect arrays exists, either as a regular
// file or as a logical file in a MultiFile.
bool hasArrayFile(const std::string& tabName, bool useMultiFile) {
  if (useMultiFile) {
    return MultiFileBase::openMF(tabName + "/table.mf")->fileId("table.f1i", false) >= 0;
  }
  return File(tabName + "/table.f1i").exists();
}

// Test that removing the data manager also removes its indirect array file.
void testRemoveIndArrayFile(StorageOption::Option option) {
  const std::string tabName("tStandardStMan_tmp.rmind");
  const bool useMultiFile = (option == StorageOption::MultiFile);
  {
    TableDesc td;
    td.addColumn(ScalarColumnDesc<int>("keep"));
    td.addColumn(ArrayColumnDesc<float>("ind1"));
    td.addColumn(ArrayColumnDesc<float>("ind2"));
    SetupNewTable newtab(tabName, td, Table::New, StorageOption(option));
    StandardStMan stman1("stman1");
    StandardStMan stman2("stman2");
    newtab.bindColumn("keep", stman1);
    newtab.bindColumn("ind1", stman2);
    newtab.bindColumn("ind2", stman2);
    Table tab(newtab, 10);
    ArrayColumn<float> ind1(tab, "ind1");
    ArrayColumn<float> ind2(tab, "ind2");
    for (rownr_t i = 0; i < tab.nrow(); i++) {
      ind1.put(i, Vector<float>(100, 1));
      ind2.put(i, Vector<float>(100, 2));
    }
  }
  AlwaysAssertExit(hasArrayFile(tabName, useMultiFile));
  {
    // The data manager is still in use, so its array file must be kept.
    Table tab(tabName, Table::Update);
    tab.removeColumn("ind1");
  }
  AlwaysAssertExit(hasArrayFile(tabName, useMultiFile));
  {
    Table tab(tabName, Table::Update);
    ArrayColumn<float> ind2(tab, "ind2");
    AlwaysAssertExit(allEQ(ind2(9), Vector<float>(100, 2)));
    tab.removeColumn("ind2");
  }
  AlwaysAssertExit(!hasArrayFile(tabName, useMultiFile));
  {
    // The table must still be usable.
    Table tab(tabName);
    AlwaysAssertExit(tab.nrow() == 10);
    ScalarColumn<int>(tab, "keep")(9);
  }
  Table(tabName, Table::Update).markForDelete();
}

int main(int argc, const char* argv[]) {
  /// DataManager::MAXROWNR32 = 0;
  unsigned int aNr = 250;
  if (argc > 1) {
    istringstream anIstr(argv[1]);
    anIstr >> aNr;
  }
  try {
    init(aNr, 0);
    init(aNr, 1);
    deleteRow(0);
    deleteRow(17);
    // delete and restore Column 1 (should use perfect fit)
    deleteAndRestore();
    //
    putColumnTest();
    // delete middle Column
    deleteColumn("Col-2");
    // add a Bool Column Should fit in freed space
    addColumn(TpBool);
    // add a DComplex Column Should use new index && space
    addColumn(TpDComplex);
    // delete first Column
    deleteColumn("Col-1");
    // delete last Column
    deleteColumn("Col-3");
    addDirectArrays();
    addIndStringArray();
    addIndArray();
    Vector<rownr_t> aNrRows(3);
    for (unsigned int i = 0; i < 3; i++) {
      aNrRows(i) = i + 3;
    }
    deleteRows(aNrRows);
    deleteColumn("Col-7");
    addColumn(TpString);
    // remove all remaining rows to check freebucket performance
    Vector<rownr_t> aNewNrRows(15);
    for (unsigned int i = 0; i < 15; i++) {
      aNewNrRows(i) = i;
    }
    deleteRows(aNewNrRows);

    // Test if writing an indirect array multiple times does not
    // increase the file size.
    testInd();
    testInd2();

    testRemoveIndArrayFile(StorageOption::SepFile);
    testRemoveIndArrayFile(StorageOption::MultiFile);

  } catch (std::exception& x) {
    cout << "Caught an exception: " << x.what() << endl;
    return 1;
  }
  return 0;  // exit with success status
}

void initArrays(Cube<float>& arrf, Vector<DComplex>& arrdc, Cube<bool>& arrb) {
  // The static_cast is a workaround for an SGI compiler bug
  indgen(static_cast<Cube<float>&>(arrf));
  arrdc(0) = DComplex(1.2, 3.4);
  arrdc(1) = DComplex(-2.3, 5.6);
  IPosition shape(arrb.shape());
  unsigned int n = 0;
  for (int i = 0; i < shape(2); i++) {
    for (int j = 0; j < shape(1); j++) {
      for (int k = 0; k < shape(0); k++) {
        if (n++ % 3 == 2) {
          arrb(k, j, i) = true;
        } else {
          arrb(k, j, i) = false;
        }
      }
    }
  }
}

void info(const Table aTable) {
  for (unsigned int i = 0; i < aTable.tableDesc().ncolumn(); i++) {
    cout << aTable.tableDesc().columnNames()(i) << ": "
         << aTable.tableDesc().columnDesc(i).dataType() << endl;
    if (aTable.tableDesc().columnDesc(i).dataType() == TpInt) {
      if (aTable.tableDesc().columnNames()(i) == "Col-11") {
        ArrayColumn<int> ad(aTable, aTable.tableDesc().columnNames()(i));
        cout << ad.getColumn() << endl;
      } else {
        ScalarColumn<int> aa(aTable, aTable.tableDesc().columnNames()(i));
        cout << aa.getColumn() << endl;
      }
    } else if (aTable.tableDesc().columnDesc(i).dataType() == TpBool) {
      if (aTable.tableDesc().columnNames()(i) == "Col-8") {
        ArrayColumn<bool> ad(aTable, aTable.tableDesc().columnNames()(i));
        cout << ad.getColumn() << endl;
      } else {
        ScalarColumn<bool> ab(aTable, aTable.tableDesc().columnNames()(i));
        cout << ab.getColumn() << endl;
      }
    } else if (aTable.tableDesc().columnDesc(i).dataType() == TpDComplex) {
      if (aTable.tableDesc().columnNames()(i) == "Col-7") {
        ArrayColumn<DComplex> ad(aTable, aTable.tableDesc().columnNames()(i));
        cout << ad.getColumn() << endl;
      } else {
        ScalarColumn<DComplex> ac(aTable, aTable.tableDesc().columnNames()(i));
        cout << ac.getColumn() << endl;
      }
    } else if (aTable.tableDesc().columnDesc(i).dataType() == TpFloat) {
      if (aTable.tableDesc().columnNames()(i) == "Col-6") {
        ArrayColumn<float> ad(aTable, aTable.tableDesc().columnNames()(i));
        cout << ad.getColumn() << endl;
      } else {
        ScalarColumn<float> ad(aTable, aTable.tableDesc().columnNames()(i));
        cout << ad.getColumn() << endl;
      }
    } else if (aTable.tableDesc().columnDesc(i).dataType() == TpString) {
      if (aTable.tableDesc().columnNames()(i) == "Col-9") {
        ArrayColumn<std::string> ad(aTable, aTable.tableDesc().columnNames()(i));
        cout << ad.getColumn() << endl;
      } else {
        ScalarColumn<std::string> ad(aTable, aTable.tableDesc().columnNames()(i));
        cout << ad.getColumn() << endl;
      }
    } else {
      cout << "Sorry, datatype not implemented yet." << endl;
    }
  }
}

// First build a description.
void init(unsigned int aBucketSize, unsigned int aMode) {
  Table aTable;
  if (aMode == 0) {
    DataManager::registerCtor("StandardStMan", StandardStMan::makeObject);
    // Build the table description.
    TableDesc td("", "1", TableDesc::Scratch);
    td.comment() = "A test of class TableDesc";
    td.addColumn(ScalarColumnDesc<DComplex>("Col-1"));
    td.addColumn(ScalarColumnDesc<int>("Col-2"));
    td.addColumn(ScalarColumnDesc<bool>("Col-3"));

    // Now create a new table from the description.
    SetupNewTable aNewTab("tStandardStMan_tmp.data", td, Table::New);
    // Create a storage manager for it.
    StandardStMan aSm1("SSM", aBucketSize);
    aNewTab.bindAll(aSm1);
    aTable = Table(aNewTab, 10);
  } else {
    aTable = Table("tStandardStMan_tmp.data", Table::Update);
  }

  ScalarColumn<DComplex> aa(aTable, "Col-1");
  ScalarColumn<int> ab(aTable, "Col-2");
  ScalarColumn<bool> ac(aTable, "Col-3");

  // fill columns with data
  unsigned int i;
  unsigned int j = 0;
  for (i = 0; i < 10; i++) {
    if (aMode == 1) {
      aTable.addRow();
      j = 10;
    }
    DComplex a(i + j, (i + j) * 2);
    aa.put(i + j, a);
    ab.put(i + j, i + j);
    bool b;
    if ((i + j) % 2 == 0) {
      b = true;
    } else {
      b = false;
    }
    ac.put(i + j, b);
  }

  if (aMode == 0) {
    cout << "after creation" << endl;
  } else {
    cout << "after reopening and adding 10 rows" << endl;
  }
  ROStandardStManAccessor anA(aTable, "SSM");
  anA.showBaseStatistics(cout);
  anA.showIndexStatistics(cout);
  cout << endl << endl;

  // Print column data
  info(aTable);
}

void deleteRow(const unsigned int aRow) {
  Table aTable = Table("tStandardStMan_tmp.data", Table::Update);

  ScalarColumn<DComplex> aa(aTable, "Col-1");

  // Make sure ColumnCache is filled.
  aa(0);

  aTable.removeRow(aRow);

  cout << "after removing row: " << aRow << endl;

  ROStandardStManAccessor anA(aTable, "SSM");
  anA.showBaseStatistics(cout);
  anA.showIndexStatistics(cout);
  cout << endl << endl;

  // Print column data
  info(aTable);
}

void deleteRows(const Vector<rownr_t>& aNrRows) {
  Table aTable = Table("tStandardStMan_tmp.data", Table::Update);

  ScalarColumn<DComplex> ae(aTable, "Col-5");

  // Make sure ColumnCache is filled.
  ae(0);

  aTable.removeRow(aNrRows);

  cout << "after removing several rows at once: " << endl;
  ROStandardStManAccessor anA(aTable, "SSM");
  anA.showBaseStatistics(cout);
  anA.showIndexStatistics(cout);
  cout << endl << endl;

  // Print column data
  info(aTable);
}

void deleteColumn(const std::string aColumn) {
  Table aTable = Table("tStandardStMan_tmp.data", Table::Update);

  cout << "Try to remove Column:" << aColumn << endl;

  aTable.removeColumn(aColumn);

  cout << "After removing Column: " << aColumn << endl;
  ROStandardStManAccessor anA(aTable, "SSM");
  anA.showBaseStatistics(cout);
  anA.showIndexStatistics(cout);
  cout << endl << endl;

  // Print column data
  info(aTable);
}

void deleteAndRestore() {
  Table aTable = Table("tStandardStMan_tmp.data", Table::Update);

  ScalarColumn<DComplex> ac(aTable, "Col-1");
  cout << "Try to remove Column 1 after saving the contents" << endl;
  Vector<DComplex> save = ac.getColumn();
  aTable.removeColumn("Col-1");

  cout << "After removing Column 1" << endl;
  ROStandardStManAccessor anA(aTable, "SSM");
  anA.showBaseStatistics(cout);
  anA.showIndexStatistics(cout);
  cout << endl << endl;

  // Print column data
  info(aTable);

  cout << "Try to restore Column 1" << endl;
  aTable.addColumn(ScalarColumnDesc<DComplex>("Col-1"));

  if (aTable.tableDesc().isColumn("Col-1")) {
    ac.attach(aTable, "Col-1");
  }

  // refill again
  ac.putColumn(save);

  cout << "After restoring Column1:" << endl;
  anA.showBaseStatistics(cout);
  anA.showIndexStatistics(cout);
  cout << endl << endl;

  // Print column data
  info(aTable);
}

void addColumn(DataType aDataType) {
  Table aTable = Table("tStandardStMan_tmp.data", Table::Update);
  ScalarColumn<bool> ad;
  ScalarColumn<DComplex> ae;
  ScalarColumn<std::string> aj;

  switch (aDataType) {
    case TpBool:
      cout << "Try to add Column: Col-4 and fill it. " << endl
           << "It Should be using space just freed up" << endl;

      aTable.addColumn(ScalarColumnDesc<bool>("Col-4"));

      if (aTable.tableDesc().isColumn("Col-4")) {
        ad.attach(aTable, "Col-4");
      }

      // fill new column with data
      unsigned int i;
      bool b;
      for (i = 0; i < aTable.nrow(); i++) {
        if (i < 10) {
          b = true;
        } else {
          b = false;
        }
        ad.put(i, b);
      }
      break;
    case TpDComplex:
      cout << "Try to add Column: Col-5 and fill it. " << endl
           << "It should make a new index because there's not enough free space" << endl;

      aTable.addColumn(ScalarColumnDesc<DComplex>("Col-5"));

      if (aTable.tableDesc().isColumn("Col-5")) {
        ae.attach(aTable, "Col-5");
      }

      // fill new column with data
      for (unsigned int i = 0; i < aTable.nrow(); i++) {
        DComplex a(aTable.nrow() - i, i);
        ae.put(i, a);
      }
      break;
    case TpString: {
      cout << "Try to add a string Column: Col-10 and fill it. " << endl;

      aTable.addColumn(ScalarColumnDesc<std::string>("Col-10"));

      if (aTable.tableDesc().isColumn("Col-10")) {
        aj.attach(aTable, "Col-10");
      }

      std::string aString("String-1");

      // fill new column with data
      for (unsigned int i = 0; i < aTable.nrow(); i++) {
        aj.put(i, aString);
        aString += " " + std::to_string(i);
      }
    } break;
    default:
      cout << "Not implemented yet" << endl;
      break;
  }

  ROStandardStManAccessor anA(aTable, "SSM");
  anA.showBaseStatistics(cout);
  anA.showIndexStatistics(cout);
  cout << endl << endl;
  info(aTable);
}

void addDirectArrays() {
  Table aTable = Table("tStandardStMan_tmp.data", Table::Update);
  ArrayColumn<float> af;
  ArrayColumn<DComplex> ag;
  ArrayColumn<bool> ah;

  cout << "Trying to add a few  Direct Array Columns." << endl;

  aTable.addColumn(ArrayColumnDesc<float>("Col-6", IPosition(3, 2, 3, 1), ColumnDesc::Direct));

  aTable.addColumn(ArrayColumnDesc<DComplex>("Col-7", IPosition(1, 2), ColumnDesc::Direct));

  aTable.addColumn(ArrayColumnDesc<bool>("Col-8", IPosition(3, 5, 7, 1), ColumnDesc::Direct));

  Cube<float> arrf(IPosition(3, 2, 3, 1));
  Vector<DComplex> arrdc(2);
  Cube<bool> arrb(IPosition(3, 5, 7, 1));
  initArrays(arrf, arrdc, arrb);

  if (aTable.tableDesc().isColumn("Col-6")) {
    af.attach(aTable, "Col-6");
  }
  if (aTable.tableDesc().isColumn("Col-7")) {
    ag.attach(aTable, "Col-7");
  }
  if (aTable.tableDesc().isColumn("Col-8")) {
    ah.attach(aTable, "Col-8");
  }

  for (unsigned int i = 0; i < aTable.nrow(); i++) {
    af.put(i, arrf);
    ag.put(i, arrdc);
    ah.put(i, arrb);
    arrf += (float)(arrf.nelements());
    arrdc += DComplex(2, 3);
  }

  ROStandardStManAccessor anA(aTable, "SSM");
  anA.showBaseStatistics(cout);
  anA.showIndexStatistics(cout);
  cout << endl << endl;

  info(aTable);
}

void addIndStringArray() {
  Table aTable = Table("tStandardStMan_tmp.data", Table::Update);
  ArrayColumn<std::string> ai;

  cout << "Trying to add an  indirect String Array Column." << endl;

  aTable.addColumn(ArrayColumnDesc<std::string>("Col-9"));

  Vector<std::string> arrs(5);
  arrs(0) = "Start-1";
  arrs(1) = "Start-2";
  arrs(2) = "Start-3";
  arrs(3) = "Start-4";
  arrs(4) = "Start-5";

  if (aTable.tableDesc().isColumn("Col-9")) {
    ai.attach(aTable, "Col-9");
  }

  for (unsigned int i = 0; i < aTable.nrow(); i++) {
    ai.put(i, arrs);
    for (unsigned int j = 0; j < 5; j++) {
      arrs(j) += " " + std::to_string(i);
    }
  }

  ROStandardStManAccessor anA(aTable, "SSM");
  anA.showBaseStatistics(cout);
  anA.showIndexStatistics(cout);
  cout << endl << endl;

  info(aTable);
}

void addIndArray() {
  Table aTable = Table("tStandardStMan_tmp.data", Table::Update);
  ArrayColumn<int> ak;

  cout << "Trying to add an  indirect Array Column." << endl;

  aTable.addColumn(ArrayColumnDesc<int>("Col-11"));

  Vector<int> arrs(5);
  arrs(0) = 1;
  arrs(1) = 2;
  arrs(2) = 3;
  arrs(3) = 4;
  arrs(4) = 5;

  if (aTable.tableDesc().isColumn("Col-11")) {
    ak.attach(aTable, "Col-11");
  }

  for (unsigned int i = 0; i < aTable.nrow(); i++) {
    ak.put(i, arrs);
    for (unsigned int j = 0; j < 5; j++) {
      arrs(j) += i;
    }
  }

  ROStandardStManAccessor anA(aTable, "SSM");
  anA.showBaseStatistics(cout);
  anA.showIndexStatistics(cout);
  cout << endl << endl;

  info(aTable);
}

void putColumnTest() {
  Table aTable = Table("tStandardStMan_tmp.data", Table::Update);

  ScalarColumn<int> ab(aTable, "Col-2");

  // put value 3 in rownr 5
  ab.put(5, 3);
  AlwaysAssertExit(ab(5) == 3);

  // put value 4 in column
  ab.putColumn(ab.getColumn() + 1);
  AlwaysAssertExit(ab(5) == 4);
}
