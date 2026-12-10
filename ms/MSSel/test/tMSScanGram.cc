// # Copyright (C) 1995,1996,1997,1999,2001,2002,2005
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

#include <casacore/casa/aips.h>
#include <casacore/casa/Exceptions/Error.h>
#include <casacore/casa/BasicSL/String.h>
#include <casacore/casa/iostream.h>

#include <casacore/tables/TaQL/ExprNode.h>
#include <casacore/tables/Tables/RefRows.h>
#include <casacore/ms/MeasurementSets/MSColumns.h>
#include <casacore/casa/Arrays/Matrix.h>
#include <casacore/casa/Arrays/Cube.h>
#include <casacore/casa/Arrays/ArrayMath.h>
#include <casacore/casa/Arrays/ArrayUtil.h>
#include <casacore/casa/Logging/LogIO.h>
#include <casacore/casa/OS/File.h>
#include <casacore/casa/Containers/Record.h>
#include <casacore/casa/Utilities/Assert.h>
#include <casacore/casa/IO/AipsIO.h>
#include <casacore/casa/IO/ByteIO.h>

#include <casacore/ms/MSSel/MSScanGram.h>
#include <casacore/ms/MeasurementSets/MeasurementSet.h>
#include <casacore/tables/Tables/Table.h>
#include <casacore/tables/Tables/TableDesc.h>
#include <casacore/tables/Tables/TableRecord.h>

#include <casacore/casa/iostream.h>

#include <casacore/casa/Utilities/Assert.h>
#include <casacore/casa/Inputs.h>

#include <casacore/casa/namespace.h>

#include <string>

int main(int argc, const char* argv[]) {
  if (argc != 2) {
    cout << "Usage: " << argv[0] << " MS_filename" << std::endl;
    return 0;
  }
  try {
    cout << "before ms constructor called " << std::endl;
    const std::string msName = argv[1];
    MeasurementSet ms(msName);
    MeasurementSet* mssel;
    cout << "Original table has rows " << ms.nrow() << std::endl;
    Vector<int> selectedIds;
    const TableExprNode node = msScanGramParseCommand(&ms, "1", selectedIds);
    if (!node.isNull()) {
      cout << "TableExprNode has rows = " << node.nrow() << std::endl;
      Table tablesel(ms.tableName(), Table::Update);
      mssel = new MeasurementSet(tablesel(node, node.nrow()));
      cout << "After mssel constructor called " << std::endl;
      mssel->rename(ms.tableName() + "/SELECTED_TABLE", Table::Scratch);
      mssel->flush();
      if (mssel->nrow() == 0) {
        cout << "Check your input, No data selected" << std::endl;
      } else {
        cout << "selected table has rows " << mssel->nrow() << std::endl;
      }
      delete mssel;
    } else {
      cout << "ERROR: failed to parse expression " << std::endl;
    }
  } catch (std::exception& x) {
    cout << "ERROR: " << x.what() << std::endl;
    return 1;
  }
  return 0;
}
