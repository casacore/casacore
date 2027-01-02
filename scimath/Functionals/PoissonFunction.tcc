// # Copyright (C) 2002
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

#ifndef SCIMATH_POISSONFUNCTION_TCC
#define SCIMATH_POISSONFUNCTION_TCC

#include <casacore/scimath/Functionals/PoissonFunction.h>
#include <casacore/casa/BasicSL/Constants.h>
#include <casacore/casa/BasicMath/Math.h>

#include <cmath>

namespace casacore {  // # NAMESPACE CASACORE - BEGIN

template <class T>
T poissonProbability(int x, const T &lambda) {
  if (x < 0) return T(0);
  if (x == 0) return exp(-1 * lambda);
  // Scale lambda before taking the power, because lambda^x and x! overflow for large x.
  const double count = x;
  return pow(lambda * exp(-1 * (lambda + std::lgamma(count + 1)) / count), x);
}

// # Constructors

// # Operators
template <class T>
T PoissonFunction<T>::eval(typename Function<T>::FunctionArg x) const {
  int xVal = static_cast<int>(x[0]);
  return param_p[HEIGHT] * poissonProbability(xVal, param_p[LAMBDA]);
}

// # Member functions

}  // namespace casacore

#endif
