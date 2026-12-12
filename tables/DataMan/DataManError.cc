// # DataManError.cc: Storage manager error classes
// # Copyright (C) 1994,1995,1996,2000,2003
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

#include <casacore/tables/DataMan/DataManError.h>

#include <string>

namespace casacore {  // # NAMESPACE CASACORE - BEGIN

// Implementation of DataManager error classes.

DataManError::DataManError() : AipsError("Table DataManager error") { ; }
DataManError::DataManError(const std::string& str) : AipsError("Table DataManager error: " + str) {
  ;
}
DataManError::~DataManError() noexcept { ; }

DataManInternalError::DataManInternalError(const std::string& str)
    : DataManError("Internal error: " + str) {
  ;
}
DataManInternalError::~DataManInternalError() noexcept { ; }

DataManUnknownCtor::DataManUnknownCtor(const std::string& msg) : DataManError(msg) {}
DataManUnknownCtor::~DataManUnknownCtor() noexcept {}

DataManInvDT::DataManInvDT() : DataManError("Invalid data type") { ; }
DataManInvDT::DataManInvDT(const std::string& name)
    : DataManError("Invalid data type when accessing column " + name) {
  ;
}
DataManInvDT::~DataManInvDT() noexcept { ; }

DataManInvOper::DataManInvOper() : DataManError("Invalid operation") { ; }
DataManInvOper::DataManInvOper(const std::string& s) : DataManError("Invalid operation: " + s) { ; }
DataManInvOper::~DataManInvOper() noexcept { ; }

DataManUnknownVirtualColumn::DataManUnknownVirtualColumn(const std::string& columnName,
                                                         const std::string& engineName)
    : DataManError("column " + columnName + " is unknown to virtual column engine " + engineName) {
  ;
}
DataManUnknownVirtualColumn::~DataManUnknownVirtualColumn() noexcept { ; }

TSMError::TSMError(const std::string& s) : DataManError("TiledStMan: " + s) { ; }
TSMError::~TSMError() noexcept { ; }

}  // namespace casacore
