// # AipsrcBool.cc: Specialisation for AipsrcValue<Bool>
// # Copyright (C) 1995,1996,1997,1998,2000,2001,2002,2003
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
#include <casacore/casa/sstream.h>

#include <string>

namespace casacore {  // # NAMESPACE CASACORE - BEGIN

bool AipsrcValue<bool>::find(bool &value, const std::string &keyword) {
  std::string res;
  bool x = Aipsrc::find(res, keyword, 0);
  if (x)
    value = (res.size() > 0 && (res[0] == 't' || res[0] == 'T' || res[0] == 'y' || res[0] == 'Y' ||
                                (res[0] >= '1' && res[0] <= '9')));
  return x;
}

bool AipsrcValue<bool>::find(bool &value, const std::string &keyword, const bool &deflt) {
  return (find(value, keyword) ? true : (value = deflt, false));
}

unsigned int AipsrcValue<bool>::registerRC(const std::string &keyword, const bool &deflt) {
  std::lock_guard<std::mutex> lock(theirMutex);
  const unsigned int n = Aipsrc::registerRC(keyword, ntlst);
  if (n > tlst.size()) tlst.resize(n);
  find(reinterpret_cast<bool &>(tlst[n - 1]), keyword, deflt);
  return n;
}

bool AipsrcValue<bool>::get(unsigned int keyword) {
  std::lock_guard<std::mutex> lock(theirMutex);
  AlwaysAssert(keyword > 0 && keyword <= tlst.size(), AipsError);
  return tlst[keyword - 1];
}

void AipsrcValue<bool>::set(unsigned int keyword, const bool &deflt) {
  std::lock_guard<std::mutex> lock(theirMutex);
  AlwaysAssert(keyword > 0 && keyword <= tlst.size(), AipsError);
  tlst[keyword - 1] = deflt;
}

void AipsrcValue<bool>::save(unsigned int keyword) {
  std::lock_guard<std::mutex> lock(theirMutex);
  AlwaysAssert(keyword > 0 && keyword <= tlst.size(), AipsError);
  ostringstream oss;
  if (tlst[keyword - 1]) {
    oss << "true";
  } else {
    oss << "false";
  }
  Aipsrc::save(ntlst[keyword - 1], oss.str());
}

}  // namespace casacore
