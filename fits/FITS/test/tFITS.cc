// # tFITS.cc: This program tests the simple FITS wrappers
// # Copyright (C) 1993,1994,1995,1999,2002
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

// # Includes

#if !defined(AIPS_DEBUG)
#define AIPS_DEBUG
#endif

#include <unistd.h>
#include <string>
#include <casacore/casa/aips.h>
#include <casacore/casa/Utilities/Assert.h>
#include <casacore/fits/FITS/BasicFITS.h>
#include <casacore/casa/Arrays/Array.h>
#include <casacore/casa/Arrays/Vector.h>
#include <casacore/casa/Arrays/Matrix.h>
#include <casacore/casa/Arrays/IPosition.h>
#include <casacore/casa/Arrays/ArrayMath.h>
#include <casacore/casa/Arrays/ArrayLogical.h>
#include <casacore/casa/iostream.h>

#include <casacore/casa/namespace.h>
int main() {
  const char *file = "test.fits";
  Matrix<float> m(512, 512), m2;

  // Create a wedge; rows in a matrix normally are columns in an image,
  // i.e. the result might be the transpose of what you expect.
  for (unsigned int i = 0; i < 512; i++) {
    m.row(i) = float(i);
  }

  // Create the "optional" information
  std::map<std::string, double> mapout, mapin;
  std::string unitout, unitin;
  unitout = "Jy";
  Vector<std::string> namesout(2), namesin(2);
  namesout(0) = "X";
  namesout(1) = "Y";
  Vector<float> refout(2), refin(2), locout(2), locin(2), deltaout(2), deltain(2);
  refout = 0.0f;
  locout = 1.0f;
  deltaout = 1.0f;
  mapout["hello"] = 1.0;
  mapout["world"] = 2.0;
  std::string objectin, objectout;
  objectout = "Testing 1.2.3.";

  std::string message;

  cout << "Writing...." << endl;
  // remove the fits file if already exists
  remove(file);  // unlink() at the end does this.
  if (WriteFITS(file, m, message, unitout.c_str(), &namesout, &refout, &locout, &deltaout, &mapout,
                objectout.c_str()) == false) {
    cout << "Write failed: " << message << endl;
    return 1;
  }
  bool ok = true;

  cout << "Reading.... (will leave test.fits if program fails)" << endl;
  m2 = ReadFITS(file, ok, message, &unitin, &namesin, &refin, &locin, &deltain, &mapin, &objectin);
  if (ok == false) {
    cout << "Read failed: " << message << endl;
    return 1;
  }
  // Could fail just for roundoff reasons, but likely ok
  AlwaysAssertExit(allEQ(m, m2));

  AlwaysAssertExit(unitout == unitin);
  AlwaysAssertExit(allEQ(namesout, namesin));
  AlwaysAssertExit(allEQ(refout, refin));
  AlwaysAssertExit(allEQ(locout, locin));
  AlwaysAssertExit(allEQ(deltaout, deltain));
  AlwaysAssertExit(mapin["HELLO"] == 1.0);
  AlwaysAssertExit(mapin["WORLD"] == 2.0);
  AlwaysAssertExit(objectout == objectin);

  unlink(file);
  cout << "OK\n";
  return 0;
}
