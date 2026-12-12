// # Block_tmpl.cc: Explicit Block template instantiations
// # Copyright (C) 2015
// # Associated Universities, Inc. Washington DC, USA,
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
#include <casacore/casa/Containers/Block.h>

#include <string>

// # Instantiate extern templates for often used types.
namespace casacore {
template class Block<bool>;
template class Block<char>;
template class Block<short>;
template class Block<unsigned short>;
template class Block<int>;
template class Block<unsigned int>;
template class Block<int64_t>;
template class Block<float>;
template class Block<double>;
template class Block<Complex>;
template class Block<DComplex>;
template class Block<std::string>;
template class Block<void*>;
}  // namespace casacore
