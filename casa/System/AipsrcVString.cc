// # AipsrcVString.cc: Specialisation for AipsrcVector<std::string>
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

#include <casacore/casa/System/AipsrcVector.h>
#include <casacore/casa/BasicSL/String.h>
#include <casacore/casa/Utilities/Regex.h>
#include <casacore/casa/Utilities/Assert.h>
#include <casacore/casa/Arrays/Vector.h>
#include <casacore/casa/sstream.h>

#include <string>

namespace casacore {  // # NAMESPACE CASACORE - BEGIN

bool AipsrcVector<std::string>::find(Vector<std::string> &value, const std::string &keyword) {
  std::string res;
  bool x = Aipsrc::find(res, keyword, 0);
  if (x) {
    const Regex ws("[ 	]+");
    RegexReplaceAll(res, ws, " ");
    int m = std::count(res.begin(), res.end(), ' ') + 1;
    std::string *nres = new std::string[m];
    m = split(res, nres, m, " ");
    value = Vector<std::string>(m);
    for (int i = 0; i < m; i++) {
      value(i) = nres[i];
    }
    delete[] nres;
  }
  return x;
}

bool AipsrcVector<std::string>::find(Vector<std::string> &value, const std::string &keyword,
                                     const Vector<std::string> &deflt) {
  return (find(value, keyword) ? true : (value = deflt, false));
}

unsigned int AipsrcVector<std::string>::registerRC(const std::string &keyword,
                                                   const Vector<std::string> &deflt) {
  std::lock_guard<std::mutex> lock(theirMutex);
  const unsigned int n = Aipsrc::registerRC(keyword, ntlst);
  if (n > tlst.size()) tlst.resize(n);
  find(tlst[n - 1], keyword, deflt);
  return n;
}

const Vector<std::string> AipsrcVector<std::string>::get(unsigned int keyword) {
  std::lock_guard<std::mutex> lock(theirMutex);
  AlwaysAssert(keyword > 0 && keyword <= tlst.size(), AipsError);
  return tlst[keyword - 1];
}

void AipsrcVector<std::string>::set(unsigned int keyword, const Vector<std::string> &deflt) {
  std::lock_guard<std::mutex> lock(theirMutex);
  AlwaysAssert(keyword > 0 && keyword <= tlst.size(), AipsError);
  tlst[keyword - 1].resize(deflt.nelements());
  tlst[keyword - 1] = deflt;
}

void AipsrcVector<std::string>::save(unsigned int keyword) {
  std::lock_guard<std::mutex> lock(theirMutex);
  AlwaysAssert(keyword > 0 && keyword <= tlst.size(), AipsError);
  ostringstream oss;
  const int n = (tlst[keyword - 1]).nelements();
  for (int i = 0; i < n; i++) oss << " " << (tlst[keyword - 1])(i);
  Aipsrc::save((ntlst)[keyword - 1], oss.str());
}

}  // namespace casacore
