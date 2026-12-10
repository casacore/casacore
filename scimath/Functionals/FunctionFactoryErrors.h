// # FunctionFactoryErrors:  Exception classes for use by FunctionFactories & clients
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

#ifndef SCIMATH_FUNCTIONFACTORYERRORS_H
#define SCIMATH_FUNCTIONFACTORYERRORS_H

#include <casacore/casa/aips.h>
#include <casacore/casa/Exceptions/Error.h>

#include <string>

namespace casacore {  // # NAMESPACE CASACORE - BEGIN

class FunctionFactoryError : public AipsError {
 public:
  FunctionFactoryError(const std::string& message, Category c = GENERAL) : AipsError(message, c) {}
  virtual ~FunctionFactoryError() noexcept;
};

class UnrecognizedFunctionError : public FunctionFactoryError {
 public:
  // create an exception indicating that the a function of the given name
  // is not recognized
  UnrecognizedFunctionError(const std::string& name, Category c = INVALID_ARGUMENT)
      : FunctionFactoryError(std::string("Unrecognized function: ") + name, c), fname(name) {}
  virtual ~UnrecognizedFunctionError() noexcept;

  const std::string& getName() { return fname; }

 private:
  std::string fname;
};

class InvalidSerializationError : public FunctionFactoryError {
 public:
  // create an exception indicating a Record serialization of a
  // Function is invalid.  The error message will be a "Invalid function
  // description in  record: " + reason.
  InvalidSerializationError(const std::string& reason, Category c = GENERAL)
      : FunctionFactoryError(preamble + reason, c), reas(reason) {}

  virtual ~InvalidSerializationError() noexcept;
  const std::string& getReason() { return reas; }

  static const std::string preamble;

 private:
  std::string reas;
};

class FieldNotFoundError : public InvalidSerializationError {
 public:
  FieldNotFoundError(const std::string& field, Category c = GENERAL)
      : InvalidSerializationError(std::string("No ") + field + " defined", c), fname(field) {}
  virtual ~FieldNotFoundError() noexcept;

 private:
  std::string fname;
};

}  // namespace casacore

#endif
