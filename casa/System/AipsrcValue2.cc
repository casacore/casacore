// # AipsrcValue2.cc: Class to read values from the Aipsrc general resource files
// # Copyright (C) 1995,1996,1997,1998,1999,2001,2002,2003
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

#include <casacore/casa/System/AipsrcValue.h>
#include <casacore/casa/Utilities/Assert.h>
#include <casacore/casa/Quanta/Quantum.h>
#include <casacore/casa/sstream.h>

#include <string>

namespace casacore {  // # NAMESPACE CASACORE - BEGIN

// # Instantiate extern templates for often used types.
template class AipsrcValue<bool>;
template class AipsrcValue<int>;
template class AipsrcValue<double>;
template class AipsrcValue<std::string>;

template <>
bool AipsrcValue<std::string>::find(std::string &value, const std::string &keyword, const Unit &,
                                    const Unit &) {
  std::string res;
  bool x = Aipsrc::find(res, keyword, 0);
  value = res;
  return x;
}

}  // namespace casacore
