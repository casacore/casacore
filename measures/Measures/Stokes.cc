// # Stokes.cc: Stokes parameter definitions for interface to table data
// # Copyright (C) 1994,1995,1997,2000,2001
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

#include <casacore/casa/aips.h>
#include <casacore/measures/Measures/Stokes.h>
#include <casacore/casa/BasicSL/String.h>

#include <string>

namespace casacore {  // # NAMESPACE CASACORE - BEGIN

Stokes::StokesTypes Stokes::type(int stokesNumber) {
  StokesTypes val = Undefined;
  if (stokesNumber > Undefined && stokesNumber < NumberOfTypes) {
    val = StokesTypes(stokesNumber);
  }
  return val;
}

Stokes::StokesTypes Stokes::type(const std::string &stokesName) {
  StokesTypes val = Undefined;
  std::string name = stokesName;
  ToUpperCaseInPlace(name);
  if (name == "I")
    val = I;
  else if (name == "Q")
    val = Q;
  else if (name == "U")
    val = U;
  else if (name == "V")
    val = V;
  else if (name == "RR")
    val = RR;
  else if (name == "RL")
    val = RL;
  else if (name == "LR")
    val = LR;
  else if (name == "LL")
    val = LL;
  else if (name == "XX")
    val = XX;
  else if (name == "XY")
    val = XY;
  else if (name == "YX")
    val = YX;
  else if (name == "YY")
    val = YY;
  else if (name == "RX")
    val = RX;
  else if (name == "RY")
    val = RY;
  else if (name == "LX")
    val = LX;
  else if (name == "LY")
    val = LY;
  else if (name == "XR")
    val = XR;
  else if (name == "XL")
    val = XL;
  else if (name == "YR")
    val = YR;
  else if (name == "YL")
    val = YL;
  else if (name == "PP")
    val = PP;
  else if (name == "PQ")
    val = PQ;
  else if (name == "QP")
    val = QP;
  else if (name == "QQ")
    val = QQ;
  else if (name == "RCIRCULAR")
    val = RCircular;
  else if (name == "LCIRCULAR")
    val = LCircular;
  else if (name == "LINEAR")
    val = Linear;
  else if (name == "PTOTAL")
    val = Ptotal;
  else if (name == "PLINEAR")
    val = Plinear;
  else if (name == "PFTOTAL")
    val = PFtotal;
  else if (name == "PFLINEAR")
    val = PFlinear;
  else if (name == "PANGLE")
    val = Pangle;
  return val;
}

std::string Stokes::name(StokesTypes stokesType) {
  std::string stokesName;
  switch (stokesType) {
    case Undefined:
      stokesName = "??";
      break;
    case I:
      stokesName = "I";
      break;
    case Q:
      stokesName = "Q";
      break;
    case U:
      stokesName = "U";
      break;
    case V:
      stokesName = "V";
      break;
    case RR:
      stokesName = "RR";
      break;
    case RL:
      stokesName = "RL";
      break;
    case LR:
      stokesName = "LR";
      break;
    case LL:
      stokesName = "LL";
      break;
    case XX:
      stokesName = "XX";
      break;
    case XY:
      stokesName = "XY";
      break;
    case YX:
      stokesName = "YX";
      break;
    case YY:
      stokesName = "YY";
      break;
    case RX:
      stokesName = "RX";
      break;
    case RY:
      stokesName = "RY";
      break;
    case LX:
      stokesName = "LX";
      break;
    case LY:
      stokesName = "LY";
      break;
    case XR:
      stokesName = "XR";
      break;
    case XL:
      stokesName = "XL";
      break;
    case YR:
      stokesName = "YR";
      break;
    case YL:
      stokesName = "YL";
      break;
    case PP:
      stokesName = "PP";
      break;
    case PQ:
      stokesName = "PQ";
      break;
    case QP:
      stokesName = "QP";
      break;
    case QQ:
      stokesName = "QQ";
      break;
    case RCircular:
      stokesName = "RCircular";
      break;
    case LCircular:
      stokesName = "LCircular";
      break;
    case Linear:
      stokesName = "Linear";
      break;
    case Ptotal:
      stokesName = "Ptotal";
      break;
    case Plinear:
      stokesName = "Plinear";
      break;
    case PFtotal:
      stokesName = "PFtotal";
      break;
    case PFlinear:
      stokesName = "PFlinear";
      break;
    case Pangle:
      stokesName = "Pangle";
      break;
  }
  return stokesName;
}

Vector<std::string> Stokes::allNames(bool includeUndefined) {
  unsigned int size = includeUndefined ? NumberOfTypes : NumberOfTypes - 1;
  Vector<std::string> names(size);
  unsigned int idx = 0;
  for (unsigned int i = 0; i < NumberOfTypes; i++) {
    if (includeUndefined || (StokesTypes)i != Undefined) {
      names[idx] = name((StokesTypes)i);
      idx++;
    }
  }
  return names;
}

std::optional<int> Stokes::receptor1(StokesTypes stokesType) {
  int rec1 = (stokesType - 1) % 4;
  if (rec1 < 2)
    rec1 = 0;
  else
    rec1 = 1;
  if (stokesType > Stokes::V && stokesType < Stokes::RCircular)
    return std::optional<int>(rec1);
  else
    return std::optional<int>();
}

std::optional<int> Stokes::receptor2(StokesTypes stokesType) {
  int rec2 = (stokesType - 1) % 4;
  if (rec2 == 0 || rec2 == 2)
    rec2 = 0;
  else
    rec2 = 1;
  if (stokesType > Stokes::V && stokesType < Stokes::RCircular)
    return std::optional<int>(rec2);
  else
    return std::optional<int>();
}

int Stokes::FITSValue(StokesTypes which) {
  int retval;

  switch (which) {
    case I:
      retval = 1;
      break;
    case Q:
      retval = 2;
      break;
    case U:
      retval = 3;
      break;
    case V:
      retval = 4;
      break;
    case RR:
      retval = -1;
      break;
    case LL:
      retval = -2;
      break;
    case RL:
      retval = -3;
      break;
    case LR:
      retval = -4;
      break;
    case XX:
      retval = -5;
      break;
    case YY:
      retval = -6;
      break;
    case XY:
      retval = -7;
      break;
    case YX:
      retval = -8;
      break;
    case PFlinear:
      retval = 6;
      break;
    case Pangle:
      retval = 7;
      break;
    default:
      retval = 100 + int(which);
  }
  return retval;
}

Stokes::StokesTypes Stokes::fromFITSValue(int which) {
  StokesTypes retval;

  switch (which) {
    case 1:
      retval = I;
      break;
    case 2:
      retval = Q;
      break;
    case 3:
      retval = U;
      break;
    case 4:
      retval = V;
      break;
    case -1:
      retval = RR;
      break;
    case -2:
      retval = LL;
      break;
    case -3:
      retval = RL;
      break;
    case -4:
      retval = LR;
      break;
    case -5:
      retval = XX;
      break;
    case -6:
      retval = YY;
      break;
    case -7:
      retval = XY;
      break;
    case -8:
      retval = YX;
      break;
    case 6:
      retval = PFlinear;
      break;
    case 7:
      retval = Pangle;
      break;
    default:
      retval = Stokes::type(which - 100);
  }
  return retval;
}

}  // namespace casacore
