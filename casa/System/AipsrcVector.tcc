// # AipsrcVector.cc: Read multiple values from the  Aipsrc resource files
// # Copyright (C) 1995,1996,1997,1998,2001,2002,2003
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

#ifndef CASA_AIPSRCVECTOR_TCC
#define CASA_AIPSRCVECTOR_TCC

// # Includes

#include <casacore/casa/System/AipsrcVector.h>
#include <casacore/casa/BasicSL/String.h>
#include <casacore/casa/Utilities/Regex.h>
#include <casacore/casa/Utilities/Assert.h>
#include <casacore/casa/Arrays/Vector.h>
#include <casacore/casa/Quanta/Quantum.h>
#include <casacore/casa/sstream.h>

#include <string>

namespace casacore {  // # NAMESPACE CASACORE - BEGIN

template <class T>
bool AipsrcVector<T>::find(Vector<T> &value, const std::string &keyword) {
  std::string res;
  bool x = Aipsrc::find(res, keyword, 0);
  if (x) {
    const Regex ws("[ 	]+");
    RegexReplaceAll(res, ws, " ");
    int m = std::count(res.begin(), res.end(), ' ') + 1;
    std::string *nres = new std::string[m];
    m = split(res, nres, m, " ");
    value = Vector<T>(m);
    for (int i = 0; i < m; i++) {
      istringstream instr(nres[i]);
      instr >> value(i);
    }
    delete[] nres;
  }
  return x;
}

template <class T>
bool AipsrcVector<T>::find(Vector<T> &value, const std::string &keyword, const Vector<T> &deflt) {
  return (find(value, keyword) ? true : (value = deflt, false));
}

template <class T>
bool AipsrcVector<T>::find(Vector<T> &value, const std::string &keyword, const Unit &defun,
                           const Unit &resun) {
  std::string res;
  bool x = Aipsrc::find(res, keyword, 0);
  if (x) {
    const Regex ws("[ 	]+");
    RegexReplaceAll(res, ws, " ");
    int m = std::count(res.begin(), res.end(), ' ') + 1;
    std::string *nres = new std::string[m];
    m = split(res, nres, m, " ");
    value = Vector<T>(m);
    Quantum<double> qres;
    for (int i = 0; i < m; i++) {
      istringstream instr(nres[i]);
      instr >> qres;
      if (qres.check(UnitVal::NODIM)) qres.setUnit(defun);
      value(i) = (T)qres.getValue(resun);
    }
    delete[] nres;
  }
  return x;
}

template <class T>
bool AipsrcVector<T>::find(Vector<T> &value, const std::string &keyword, const Unit &, const Unit &,
                           const Vector<T> &deflt) {
  return (find(value, keyword) ? true : (value = deflt, false));
}

template <class T>
unsigned int AipsrcVector<T>::registerRC(const std::string &keyword, const Vector<T> &deflt) {
  const unsigned int n = Aipsrc::registerRC(keyword, ntlst);
  if (n > tlst.size()) tlst.resize(n);
  find(tlst[n - 1], keyword, deflt);
  return n;
}

template <class T>
unsigned int AipsrcVector<T>::registerRC(const std::string &keyword, const Unit &defun,
                                         const Unit &resun, const Vector<T> &deflt) {
  const unsigned int n = Aipsrc::registerRC(keyword, ntlst);
  if (n > tlst.size()) tlst.resize(n);
  find(tlst[n - 1], keyword, defun, resun, deflt);
  return n;
}

template <class T>
const Vector<T> AipsrcVector<T>::get(unsigned int keyword) {
  AlwaysAssert(keyword > 0 && keyword <= tlst.nelements(), AipsError);
  return tlst[keyword - 1];
}

template <class T>
void AipsrcVector<T>::set(unsigned int keyword, const Vector<T> &deflt) {
  AlwaysAssert(keyword > 0 && keyword <= tlst.nelements(), AipsError);
  tlst[keyword - 1].resize(deflt.nelements());
  tlst[keyword - 1] = deflt;
}

template <class T>
void AipsrcVector<T>::save(unsigned int keyword) {
  AlwaysAssert(keyword > 0 && keyword <= tlst.nelements(), AipsError);
  ostringstream oss;
  const int n = (tlst[keyword - 1]).nelements();
  for (int i = 0; i < n; i++) oss << " " << (tlst[keyword - 1])(i);
  Aipsrc::save(ntlst[keyword - 1], oss.str());
}

}  // namespace casacore

#endif
