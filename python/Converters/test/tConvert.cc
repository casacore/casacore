// # tConvert.cc: Test program for libpython's C++/Python converters
// # Copyright (C) 2006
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

#include <casacore/python/Converters/PycExcp.h>
#include <casacore/python/Converters/PycBasicData.h>
#include <casacore/python/Converters/PycValueHolder.h>
#include <casacore/python/Converters/PycRecord.h>
#include <casacore/python/Converters/PycArray.h>
#include <casacore/casa/IO/ArrayIO.h>
#include <casacore/casa/BasicSL/STLIO.h>
#include <casacore/casa/Exceptions/Error.h>

#include <boost/python.hpp>

#include <string>

using namespace boost::python;

namespace casacore {
namespace python {

struct TConvert {
  TConvert() {}
  bool testbool(bool in) {
    cout << "bool " << in << endl;
    return in;
  }
  int testint(int in) {
    cout << "Int " << in << endl;
    return in;
  }
  int64_t testint64(int64_t in) {
    cout << "Int64 " << in << endl;
    return in;
  }
  int testssize(::ssize_t in) {
    cout << "ssize " << in << endl;
    return in;
  }
  float testfloat(float in) {
    cout << "Float " << in << endl;
    return in;
  }
  double testdouble(double in) {
    cout << "Double " << in << endl;
    return in;
  }
  Complex testcomplex(const Complex& in) {
    cout << "Complex " << in << endl;
    return in;
  }
  DComplex testdcomplex(const DComplex& in) {
    cout << "DComplex " << in << endl;
    return in;
  }
  std::string teststring(const std::string& in) {
    cout << "String " << in << endl;
    std::string out = in;
    return out;
  }
  std::string testunicode(const std::string& in) {
    cout << "Unicode " << in << endl;
    std::string out = in;
    return out;
  }
  Record testrecord(const Record& in) {
    cout << "Record ";
    in.print(cout);
    cout << endl;
    return in;
  }
  ValueHolder testvh(const ValueHolder& in) {
    cout << "VH " << in.dataType() << endl;
    return in;
  }
  Vector<bool> testvecbool(const Vector<bool>& in) {
    cout << "VecBool " << in << endl;
    return in;
  }
  Vector<int> testvecint(const Vector<int>& in) {
    cout << "VecInt " << in << endl;
    return in;
  }
  Vector<DComplex> testveccomplex(const Vector<DComplex>& in) {
    cout << "VecComplex " << in << endl;
    return in;
  }
  Vector<std::string> testvecstr(const Vector<std::string>& in) {
    cout << "VecStr " << in << endl;
    return in;
  }
  std::vector<bool> teststdvecbool(const std::vector<bool>& in) {
    cout << "vecbool " << in << endl;
    return in;
  }
  std::vector<unsigned int> teststdvecuint(const std::vector<unsigned int>& in) {
    cout << "vecuInt " << in << endl;
    return in;
  }
  std::vector<std::vector<unsigned int>> teststdvecvecuint(
      const std::vector<std::vector<unsigned int>>& in) {
    cout << "vecvecuInt " << in << endl;
    return in;
  }
  std::vector<ValueHolder> teststdvecvh(const std::vector<ValueHolder>& in) {
    cout << "vecvh " << in.size() << endl;
    return in;
  }
  IPosition testipos(const IPosition& in) {
    cout << "IPos " << in << endl;
    return in;
  }
  void testIterError() { throw IterError(); }
};

void testConvert() {
  class_<TConvert>("tConvert", init<>())
      .def("testbool", &TConvert::testbool)
      .def("testint", &TConvert::testint)
      .def("testint64", &TConvert::testint64)
      .def("testssize", &TConvert::testssize)
      .def("testfloat", &TConvert::testfloat)
      .def("testdouble", &TConvert::testdouble)
      .def("testcomplex", &TConvert::testcomplex)
      .def("testdcomplex", &TConvert::testdcomplex)
      .def("teststring", &TConvert::teststring)
      .def("testunicode", &TConvert::testunicode)
      .def("testrecord", &TConvert::testrecord)
      .def("testvh", &TConvert::testvh)
      .def("testvecbool", &TConvert::testvecbool)
      .def("testvecint", &TConvert::testvecint)
      .def("testveccomplex", &TConvert::testveccomplex)
      .def("testvecstr", &TConvert::testvecstr)
      .def("teststdvecbool", &TConvert::teststdvecbool)
      .def("teststdvecuint", &TConvert::teststdvecuint)
      .def("teststdvecvecuint", &TConvert::teststdvecvecuint)
      .def("teststdvecvh", &TConvert::teststdvecvh)
      .def("testipos", &TConvert::testipos)
      .def("testitererror", &TConvert::testIterError);
}

}  // namespace python
}  // namespace casacore

BOOST_PYTHON_MODULE(_tConvert) {
  // Register the required converters.
  casacore::python::register_convert_excp();
  casacore::python::register_convert_basicdata();
  casacore::python::register_convert_casa_valueholder();
  casacore::python::register_convert_casa_record();
  casacore::python::register_convert_std_vector<bool>();
  casacore::python::register_convert_std_vector<unsigned int>();
  casacore::python::register_convert_std_vector<std::vector<unsigned int>>();
  casacore::python::register_convert_std_vector<casacore::ValueHolder>();

  // Execute the test.
  casacore::python::testConvert();
}
