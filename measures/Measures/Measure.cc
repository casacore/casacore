// # Measure.cc: Physical quantities within reference frame
// # Copyright (C) 1995,1996,1997,1998,1999,2000,2001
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
#include <casacore/measures/Measures/Measure.h>
#include <casacore/casa/Utilities/MUString.h>
#include <casacore/casa/iostream.h>

#include <string>

namespace casacore {  // # NAMESPACE CASACORE - BEGIN

// # Constants

// # Constructors

// # Destructor
Measure::~Measure() {}

// # Operators

// # Member functions
unsigned int Measure::giveMe(const std::string &in, int N_name, const std::string tname[]) {
  return MUString::minimaxNC(in, N_name, tname);
}

const std::string *Measure::allTypes(int &nall, int &nextra, const unsigned int *&typ) const {
  static const int N_name = 0;
  static const int N_extra = 0;
  static const std::string *tname = nullptr;
  static const unsigned int *oname = nullptr;

  nall = N_name;
  nextra = N_extra;
  typ = oname;
  return tname;
}

bool Measure::isModel() const { return false; }

// # Global functions
std::ostream &operator<<(std::ostream &os, const Measure &meas) {
  meas.print(os);
  return os;
}

}  // namespace casacore
