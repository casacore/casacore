// # Projection.cc: this defines Projection which wraps up wcs projection
// # Copyright (C) 1997,1998,1999,2000,2001,2003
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

#include <casacore/coordinates/Coordinates/Projection.h>
#include <casacore/casa/BasicMath/Math.h>
#include <casacore/casa/Exceptions/Error.h>
#include <casacore/casa/Utilities/Regex.h>
#include <casacore/casa/BasicSL/String.h>

#include <string>

namespace casacore {  // # NAMESPACE CASACORE - BEGIN

Projection::Projection(Projection::Type which) : which_p(which), parameters_p(0) { validate(); }

Projection::Projection(Projection::Type which, const Vector<double> &parameters)
    : which_p(which), parameters_p(parameters.copy()) {
  validate();
}

Projection::Projection(const std::string &ctypeLon, const std::string &ctypeLat,
                       const Vector<double> &parameters) {
  std::string t1(ctypeLon);
  std::string t2(ctypeLat);
  which_p = type(t1, t2);
  if (which_p == N_PROJ) {
    throw(AipsError("No celestial projection found in CTYPE keywords"));
  }
  parameters_p = parameters;
  //
  validate(true);
}

Projection::Projection(const Projection &other)
    : which_p(other.which_p), parameters_p(other.parameters_p.copy()) {
  validate();
}

Projection &Projection::operator=(const Projection &other) {
  if (this != &other) {
    which_p = other.which_p;
    parameters_p.resize(other.parameters_p.nelements());
    parameters_p = other.parameters_p;
    validate();
  }

  return *this;
}

Projection::~Projection() {
  // Nothing
}

std::string Projection::name() const { return name(which_p); }

std::string Projection::name(Projection::Type proj) {
  switch (proj) {
    case AZP:
      return "AZP";
    case TAN:
      return "TAN";
    case SIN:
      return "SIN";
    case STG:
      return "STG";
    case ARC:
      return "ARC";
    case ZPN:
      return "ZPN";
    case ZEA:
      return "ZEA";
    case AIR:
      return "AIR";
    case CYP:
      return "CYP";
    case CAR:
      return "CAR";
    case MER:
      return "MER";
    case CEA:
      return "CEA";
    case COP:
      return "COP";
    case COD:
      return "COD";
    case COE:
      return "COE";
    case COO:
      return "COO";
    case BON:
      return "BON";
    case PCO:
      return "PCO";
    case SFL:
      return "SFL";
    case PAR:
      return "PAR";
    case AIT:
      return "AIT";
    case MOL:
      return "MOL";
    case CSC:
      return "CSC";
    case QSC:
      return "QSC";
    case TSC:
      return "TSC";
    case SZP:
      return "SZP";
    case HPX:
      return "HPX";
    default:
      throw(AipsError("Projection::name(Type) - unknown projection"));
  };
  return "An impossible error has occurred! NOTREACHED";
}

Projection::Type Projection::type(const std::string &name) {
  Projection::Type retval = N_PROJ;
  if (name == "AZP") {
    retval = AZP;
  } else if (name == "TAN") {
    retval = TAN;
  } else if (name == "SIN") {
    retval = SIN;
  } else if (name == "STG") {
    retval = STG;
  } else if (name == "ARC") {
    retval = ARC;
  } else if (name == "ZPN") {
    retval = ZPN;
  } else if (name == "ZEA") {
    retval = ZEA;
  } else if (name == "AIR") {
    retval = AIR;
  } else if (name == "CYP") {
    retval = CYP;
  } else if (name == "CAR") {
    retval = CAR;
  } else if (name == "MER") {
    retval = MER;
  } else if (name == "CEA") {
    retval = CEA;
  } else if (name == "COP") {
    retval = COP;
  } else if (name == "COD") {
    retval = COD;
  } else if (name == "COE") {
    retval = COE;
  } else if (name == "COO") {
    retval = COO;
  } else if (name == "BON") {
    retval = BON;
  } else if (name == "PCO") {
    retval = PCO;
  } else if (name == "GLS" || name == "SFL") {
    // The GLS projection has been renamed to SFL by Calabretta and Greisen
    // The original GLS projection in AIPS was wrong and so SFL was invented.
    // wcs routines replace GLS by SFL with no further checking, so we will
    // do the same here.

    retval = SFL;
  } else if (name == "PAR") {
    retval = PAR;
  } else if (name == "AIT") {
    retval = AIT;
  } else if (name == "MOL") {
    retval = MOL;
  } else if (name == "CSC") {
    retval = CSC;
  } else if (name == "QSC") {
    retval = QSC;
  } else if (name == "TSC") {
    retval = TSC;
  } else if (name == "SZP") {
    retval = SZP;
  } else if (name == "HPX") {
    retval = HPX;
  }

  return retval;
}

unsigned int Projection::nParameters(Projection::Type proj) {
  // return maximum number of parameters

  switch (proj) {
    case AZP:
      return 2;
    case TAN:
      return 0;
    case SIN:
      return 2;
    case STG:
      return 0;
    case ARC:
      return 0;
    case ZPN:
      return 20;
    case ZEA:
      return 0;
    case AIR:
      return 1;
    case CYP:
      return 2;
    case CAR:
      return 0;
    case MER:
      return 0;
    case CEA:
      return 1;
    case COP:
      return 2;
    case COD:
      return 2;
    case COE:
      return 2;
    case COO:
      return 2;
    case BON:
      return 1;
    case PCO:
      return 0;
    case SFL:
      return 0;
    case PAR:
      return 0;
    case AIT:
      return 0;
    case MOL:
      return 0;
    case CSC:
      return 0;
    case QSC:
      return 0;
    case TSC:
      return 0;
    case SZP:
      return 3;
    case HPX:
      return 0;
    default:
      throw(AipsError("Projection::nParameters() - unknown projection"));
  }
  return 0;  // NOTREACHED
}

unsigned int Projection::nMinParameters(Projection::Type proj) {
  // return minimum number of parameters

  switch (proj) {
    case AZP:
      return 0;
    case TAN:
      return 0;
    case SIN:
      return 0;
    case STG:
      return 0;
    case ARC:
      return 0;
    case ZPN:
      return 0;
    case ZEA:
      return 0;
    case AIR:
      return 0;
    case CYP:
      return 0;
    case CAR:
      return 0;
    case MER:
      return 0;
    case CEA:
      return 0;
    case COP:
      return 1;
    case COD:
      return 1;
    case COE:
      return 1;
    case COO:
      return 1;
    case BON:
      return 1;
    case PCO:
      return 0;
    case SFL:
      return 0;
    case PAR:
      return 0;
    case AIT:
      return 0;
    case MOL:
      return 0;
    case CSC:
      return 0;
    case QSC:
      return 0;
    case TSC:
      return 0;
    case SZP:
      return 0;
    case HPX:
      return 0;
    default:
      throw(AipsError("Projection::nMinParameters() - unknown projection"));
  }
  return 0;  // NOTREACHED
}

bool Projection::near(const Projection &other, double tol) const {
  if (which_p != other.which_p) return false;
  if (parameters_p.nelements() != other.parameters_p.nelements()) return false;

  for (unsigned int i = 0; i < parameters_p.nelements(); i++) {
    if (!casacore::near(parameters_p(i), other.parameters_p(i), tol)) return false;
  }

  return true;
}

bool Projection::isZenithal(Projection::Type proj) {
  return bool(proj == AZP || proj == TAN || proj == SIN || proj == STG || proj == ARC ||
              proj == ZPN || proj == ZEA || proj == AIR || proj == SZP);
}

void Projection::validate(const bool verbose) {
  unsigned int requiredSize = nParameters(which_p);
  unsigned int minSize = nMinParameters(which_p);
  unsigned int actualSize = parameters_p.nelements();
  if (actualSize < minSize) {
    throw(
        AipsError("Projection::validate() - there are missing"
                  "obligatory parameters"));
  } else if (requiredSize < actualSize && verbose) {
    if (!(name(which_p) == "SFL" and actualSize == 3)) {
      cerr << "Projection::validate() - " << actualSize
           << " projection parameters provided, at most " << requiredSize
           << " expected. Will try to continue ..." << endl;
    }
  } else if (actualSize < requiredSize) {  // take care of default values
    parameters_p.resize(requiredSize);
    // set the default values for the undefined parameters
    switch (which_p) {
      case AZP:
      case SIN:
      case ZPN:
        for (unsigned int i = actualSize; i < requiredSize; i++) {
          parameters_p(i) = 0.;  // all default to 0
        }
        break;
      case AIR:
        parameters_p(0) = 90.;  // default to 90. deg
        break;
      case CYP:
      case CEA:
        for (unsigned int i = actualSize; i < requiredSize; i++) {
          parameters_p(i) = 1.;  // all default to 1.
        }
        break;
      case COP:
      case COD:
      case COE:
      case COO:
        parameters_p(1) = 0.;  // second par defaults to 0
        break;
      case SZP:
        switch (actualSize) {  // absence of breaks statements intended
          case 0:
            parameters_p(0) = 0.;  // mu
            CASACORE_FALLTHROUGH;
          case 1:
            parameters_p(1) = 0.;  // phi_c
            CASACORE_FALLTHROUGH;
          case 2:
            parameters_p(2) = 90.;  // theta_c
            CASACORE_FALLTHROUGH;
          default:
            break;
        }
        break;
      default:  // this case should not happen since proj type already validated
        throw(AipsError("Projection::validate() - internal error"));
        break;
    }
  }  // end if
  return;
}

Projection::Type Projection::type(std::string &ctypeLong, std::string &ctypeLat) const {
  // Strip trailing spaces
  RTrimInPlace(ctypeLong, kExtendedWhiteSpaceCharacters);
  RTrimInPlace(ctypeLat, kExtendedWhiteSpaceCharacters);

  std::string proj1(ctypeLong.size() > 4 ? ctypeLong.substr(4) : "");
  std::string proj2(ctypeLat.size() > 4 ? ctypeLat.substr(4) : "");

  // Get rid of leading -'s
  LTrimInPlace(proj1, '-');
  LTrimInPlace(proj2, '-');

  // Get rid of spaces on both sides
  TrimInPlace(proj1, ' ');
  TrimInPlace(proj2, ' ');

  if (proj1 != proj2) {
    throw(AipsError("Projection codes must be identical"));
  }
  if (proj1.empty()) {
    throw(AipsError("No projection code given in direction axes"));
  }
  return type(proj1);
}

}  // namespace casacore
