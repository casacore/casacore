// # showtableinfo.cc: This program shows table info and contents.
// # Copyright (C) 2011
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

#include <casacore/tables/Tables/Table.h>
#include <casacore/tables/TaQL/TableParse.h>
#include <casacore/tables/Tables/TableRecord.h>
#include <casacore/tables/Tables/TableColumn.h>
#include <casacore/casa/OS/Directory.h>
#include <casacore/casa/Inputs/Input.h>
#include <stdexcept>
#include <iostream>
#include <cstdlib>                 // for mkstemp
#include <casacore/casa/string.h>  // for strerror
#include <errno.h>
#include <unistd.h>
#include <string>

using namespace casacore;
using namespace std;

int main(int argc, char* argv[]) {
  try {
    // Read the input parameters.
    Input inputs(1);
    inputs.version("2016Feb17GvD");
    inputs.create("in", "", "Input table", "string");
    inputs.create("dm", "T", "Show data manager info?", "bool");
    inputs.create("col", "T", "Show column info?", "bool");
    inputs.create("tabkey", "F", "Show table keywords?", "bool");
    inputs.create("colkey", "F", "Show column keywords?", "bool");
    inputs.create("maxval", "25", "Max nr of array values to show", "int");
    inputs.create("sub", "F", "Show info for all subtables?", "bool");
    inputs.create("sort", "F", "Sort columns in alphabetical order?", "bool");
    inputs.create("corder", "F", "Show shapes in C-order?", "bool");
    inputs.create("browse", "F", "Browse contents of table?", "bool");
    inputs.create("selcol", "", "TaQL column selection string", "string");
    inputs.create("selrow", "", "TaQL row selection string", "string");
    inputs.create("selsort", "", "TaQL sort string", "string");
    inputs.readArguments(argc, argv);

    // Get and check the input specification.
    std::string in(inputs.getString("in"));
    if (in.empty()) {
      throw AipsError(" an input table name must be given");
    }
    bool showdm = inputs.getBool("dm");
    bool showcol = inputs.getBool("col");
    bool showtabkey = inputs.getBool("tabkey");
    bool showcolkey = inputs.getBool("colkey");
    int maxval = inputs.getInt("maxval");
    bool showsub = inputs.getBool("sub");
    bool sortcol = inputs.getBool("sort");
    bool cOrder = inputs.getBool("corder");
    bool browse = inputs.getBool("browse");
    std::string selcol(inputs.getString("selcol"));
    std::string selrow(inputs.getString("selrow"));
    std::string selsort(inputs.getString("selsort"));

    // Do the selection if needed.
    Table table(in);
    Table seltab(table);
    if (!(selcol.empty() && selrow.empty() && selsort.empty())) {
      std::string command("select ");
      if (!selcol.empty()) {
        command += selcol;
      }
      command += " from " + in;
      if (!selrow.empty()) {
        command += " where " + selrow;
      }
      if (!selsort.empty()) {
        command += " orderby " + selsort;
      }
      clog << "TaQL command = " << command << endl;
      seltab = tableCommand(command).table();
    }
    // Show the table structure.
    table.showStructure(cout, showdm, showcol, showsub, sortcol, cOrder);
    table.showKeywords(cout, showsub, showtabkey, showcolkey, maxval);
    if (browse) {
      // Need to make table persistent for casabrowser.
      std::string tmpName;
      if (seltab.tableName() != table.tableName()) {
        // g++ gives a deprecated warning for tempnam.
        // Therefore we use mkstemp and close/unlink the file immediately.
        char tmpnm[] = "/tmp/shtabXXXXXX";
        int fd = mkstemp(tmpnm);
        tmpName = tmpnm;
        /// cout << "tmpnm="<<tmpName<<endl;
        // Close and delete the file.
        ::close(fd);
        ::unlink(tmpnm);
        seltab.rename(tmpName, Table::New);
      }
      clog << "Starting casabrowser " << seltab.tableName() << " ..." << endl;
      if (!system(("casabrowser " + seltab.tableName()).c_str())) {
        clog << "Could not start casabrowser; " << strerror(errno) << endl;
      }
      if (!tmpName.empty()) {
        seltab = Table();  // close table
        clog << "Removing temporary table " << tmpName << endl;
        // Use Directory instead of Table::deleteTable because the
        // latter tests if the table is writable, which it is not if
        // the underlying table is not writable.
        Directory dir(tmpName);
        dir.removeRecursive();
      }
    }
  } catch (std::exception& x) {
    cerr << x.what() << endl;
    return 1;
  }
  return 0;
}
