// # tColumnsIndexArray.cc: Test program for the ColumnsIndexArray class
// # Copyright (C) 2001,2002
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

#include <casacore/tables/Tables/ColumnsIndexArray.h>
#include <casacore/tables/Tables/TableDesc.h>
#include <casacore/tables/Tables/SetupNewTab.h>
#include <casacore/tables/Tables/Table.h>
#include <casacore/tables/Tables/ArrColDesc.h>
#include <casacore/tables/Tables/ArrayColumn.h>
#include <casacore/casa/Arrays/Array.h>
#include <casacore/casa/Arrays/ArrayMath.h>
#include <casacore/casa/IO/ArrayIO.h>
#include <casacore/casa/Containers/Record.h>
#include <casacore/casa/Containers/RecordField.h>
#include <casacore/casa/OS/Timer.h>
#include <casacore/casa/Utilities/Assert.h>
#include <casacore/casa/Exceptions/Error.h>
#include <casacore/casa/iostream.h>
#include <casacore/casa/stdio.h>

#include <casacore/casa/namespace.h>

#include <string>
// <summary>
// Test program for the ColumnsIndexArray class
// </summary>

// First build a description.
void a() {
  // Build the table description.
  TableDesc td("", "1", TableDesc::Scratch);
  td.comment() = "A test of class Table";
  td.addColumn(ArrayColumnDesc<int>("aint"));
  td.addColumn(ArrayColumnDesc<unsigned int>("auint"));
  td.addColumn(ArrayColumnDesc<std::string>("astring"));

  // Now create a new table from the description.
  const int nrrow = 10;
  SetupNewTable newtab("tColumnsIndexArray_tmp.data", td, Table::New);
  Table tab(newtab, nrrow);
  ArrayColumn<int> aint(tab, "aint");
  ArrayColumn<unsigned int> auint(tab, "auint");
  ArrayColumn<std::string> astring(tab, "astring");
  Array<int> arri(IPosition(1, 3));
  indgen(arri);
  Array<unsigned int> arrui(IPosition(1, 3));
  indgen(arrui);
  Array<std::string> arrstr(IPosition(1, 3));
  arrstr = "aa";
  for (int i = 0; i < nrrow; i++) {
    if (i % 2 == 0) {
      aint.put(i, arri);
      auint.put(i, arrui);
      astring.put(i, arrstr);
      arri += 2;
      arrui += static_cast<unsigned int>(arrui.nelements());
    }
  }
}

void b() {
  Table tab("tColumnsIndexArray_tmp.data");
  ColumnsIndexArray colInx3(tab, "aint");
  ColumnsIndexArray colInx4(tab, "auint");
  ColumnsIndexArray colInx9(tab, "astring");
  AlwaysAssertExit(!colInx3.isUnique());
  AlwaysAssertExit(colInx4.isUnique());
  AlwaysAssertExit(!colInx9.isUnique());
  RecordFieldPtr<int> aint(colInx3.accessKey(), "aint");
  RecordFieldPtr<unsigned int> auint(colInx4.accessKey(), "auint");
  RecordFieldPtr<std::string> astring(colInx9.accessKey(), "astring");
  Record rec;
  bool found;
  // Find the 15 values.
  for (unsigned int i = 0; i < 15; i++) {
    rec.define("auint", i);
    AlwaysAssertExit((colInx4.getRowNumber(found, rec) == 2 * (i / 3) && found));
  }
  // The 16th one should not be found.
  *auint = 15;
  colInx4.getRowNumber(found);
  AlwaysAssertExit(!found);

  // Find the values in the other index. They are not unique.
  for (int i = 0; i < 12; i++) {
    *aint = i;
    cout << colInx3.getRowNumbers() << endl;
  }
  *astring = "a";
  cout << colInx9.getRowNumbers() << endl;
  cout << colInx9.getRowNumbers(true) << endl;
  *astring = "aa";
  cout << colInx9.getRowNumbers() << endl;
  cout << colInx9.getRowNumbers(true) << endl;
  // Test a not unique index in an erroneous way.
  try {
    colInx9.getRowNumber(found);
  } catch (std::exception& x) {
    cout << x.what() << endl;  // values are not unique
  }
  // Test a range.
  Record lower, upper;
  lower.define("auint", static_cast<unsigned int>(2));
  upper.define("auint", static_cast<unsigned int>(6));
  cout << colInx4.getRowNumbers(lower, upper, false, false) << endl;
  cout << colInx4.getRowNumbers(lower, upper, true, false) << endl;
  cout << colInx4.getRowNumbers(lower, upper, false, true) << endl;
  cout << colInx4.getRowNumbers(lower, upper, true, true) << endl;
  cout << colInx4.getRowNumbers(lower, upper, false, false, true) << endl;
  cout << colInx4.getRowNumbers(lower, upper, true, false, true) << endl;
  cout << colInx4.getRowNumbers(lower, upper, false, true, true) << endl;
  cout << colInx4.getRowNumbers(lower, upper, true, true, true) << endl;
  upper.define("auint", static_cast<unsigned int>(3));
  cout << colInx4.getRowNumbers(lower, upper, true, true) << endl;
  cout << colInx4.getRowNumbers(lower, upper, false, false) << endl;
  cout << colInx4.getRowNumbers(lower, upper, true, true, true) << endl;
  cout << colInx4.getRowNumbers(lower, upper, false, false, true) << endl;
}

void c() {
  Table tab("tColumnsIndexArray_tmp.data", Table::Update);
  // Create the index with the special compare function.
  ColumnsIndexArray colInx0(tab, "aint");
  RecordFieldPtr<int> keyint(colInx0.accessKey(), "aint");
  ArrayColumn<int> aint(tab, "aint");
  ArrayColumn<unsigned int> auint(tab, "auint");
  // Change the values of a few columns.
  Array<int> arri(IPosition(2, 2, 4));
  Array<unsigned int> arrui(IPosition(3, 2, 3, 3));
  indgen(arri);
  indgen(arrui, static_cast<unsigned int>(15));
  aint.put(3, arri);
  auint.put(7, arrui);
  // Tell the index that some columns have changed.
  colInx0.setChanged("auint");
  *keyint = 2;
  // Should not change anything yet.
  cout << colInx0.getRowNumbers() << endl;
  colInx0.setChanged("aint");
  // Now the index knows it is changed.
  cout << colInx0.getRowNumbers() << endl;
}

int main() {
  try {
    a();
    b();
    c();
  } catch (std::exception& x) {
    cout << "Exception caught: " << x.what() << endl;
    return 1;
  }
  return 0;
}
