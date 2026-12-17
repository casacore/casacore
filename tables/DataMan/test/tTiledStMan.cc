// # tTiledStMan.cc: Test program of TiledStMan class
// # Copyright (C) 1997,1999,2000,2001,2003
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

#include <casacore/tables/DataMan/TiledStMan.h>
#include <casacore/casa/Arrays/Vector.h>
#include <casacore/casa/Arrays/ArrayUtil.h>
#include <casacore/casa/Exceptions/Error.h>
#include <casacore/casa/iostream.h>
#include <casacore/casa/sstream.h>

#include <casacore/casa/namespace.h>

#include <string>
// <summary>
// Test program for TiledStMan class.
// </summary>

// This program tests the class TiledCellStMan and related classes.
// The results are written to stdout. The script executing this program,
// compares the results with the reference output file.

void doIt(unsigned int tileSize);
IPosition getVec(unsigned int nrdim, const std::string& prompt);

int main(int argc, const char* argv[]) {
  // Get the command line arguments as cube shape, tile shape.
  if (argc < 2) {
    cout << ">>>" << endl;
    cout << "tTiledStMan tests the function makeTileShape." << endl;
    cout << "Invoke as tTiledStMan tileSize (in bytes)" << endl;
    cout << "  Eg. tTiledStMan 32768" << endl;
    cout << "<<<" << endl;
    return 0;
  }
  try {
    unsigned int tileSize;
    istringstream istr1(argv[1]);
    istr1 >> tileSize;
    doIt(tileSize);
  } catch (std::exception& x) {
    cout << "Caught an exception: " << x.what() << endl;
    return 1;
  }
  return 0;  // exit with success status
}

// First build a description.
void doIt(unsigned int tileSize) {
  // Convert the command line argument to shape.
  while (true) {
    IPosition shape = getVec(10, "cube shape (end means stop): ");
    if (shape.nelements() == 0) {
      break;
    }
    cout << "tileshape = " << TiledStMan::makeTileShape(shape, 0.5, tileSize) << endl;
  }
}

IPosition getVec(unsigned int nrdim, const std::string& prompt) {
  while (true) {
    cout << prompt;
    std::string str;
    cin >> str;
    if (str == "end") {
      return IPosition();
    }
    Vector<std::string> vec = strToVector(str);
    if (vec.nelements() > nrdim) {
      cout << "value can contain max. " << nrdim << " values" << endl;
    } else {
      bool error = false;
      IPosition pos(vec.nelements());
      for (unsigned int i = 0; i < vec.nelements(); i++) {
        istringstream istr(vec(i));
        istr >> pos(i);
        if (pos(i) < 0) {
          cout << "Value " << pos(i) << " must be >= 0" << endl;
          error = true;
          break;
        }
      }
      if (!error) {
        return pos;
      }
    }
  }
  return IPosition();
}
