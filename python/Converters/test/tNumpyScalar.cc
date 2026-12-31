// # tNumpyScalar.cc: Test the conversion of numpy scalars to C++ integers
// # Copyright (C) 2026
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

#include <casacore/casa/Arrays/IPosition.h>
#include <casacore/python/Converters/PycBasicData.h>

#include <boost/python.hpp>

#include <sys/types.h>
#include <cstdint>

// Convert a Python object to the given type and back.
template <typename T>
T convert(T value) {
  return value;
}

long long sumIPosition(const casacore::IPosition& pos) {
  long long sum = 0;
  for (size_t i = 0; i < pos.size(); ++i) {
    sum += pos[i];
  }
  return sum;
}

BOOST_PYTHON_MODULE(_tNumpyScalar) {
  casacore::python::register_convert_basicdata();
  using boost::python::def;
  def("to_short", &convert<short>);
  def("to_int", &convert<int>);
  def("to_uint", &convert<unsigned int>);
  def("to_long", &convert<long>);
  def("to_ulong", &convert<unsigned long>);
  def("to_longlong", &convert<long long>);
  def("to_ulonglong", &convert<unsigned long long>);
  def("to_int64", &convert<std::int64_t>);
  def("to_uint64", &convert<std::uint64_t>);
  def("to_ssize", &convert<::ssize_t>);
  def("sum_iposition", &sumIPosition);
}
