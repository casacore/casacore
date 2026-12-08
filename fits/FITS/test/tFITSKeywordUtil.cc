// # tFITSKeywordUtil.cc: Test program for FITSKeywordUtil
// # Copyright (C) 2002
// # Associated Universities, Inc. Washington DC, USA.
// #
// # This program is free software; you can redistribute it and/or modify it
// # under the terms of the GNU General Public License as published by the Free
// # Software Foundation; either version 2 of the License, or (at your option)
// # any later version.
// #
// # This program is distributed in the hope that it will be useful, but WITHOUT
// # ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or
// # FITNESS FOR A PARTICULAR PURPOSE.  See the GNU General Public License for
// # more details.
// #
// # You should have received a copy of the GNU General Public License along
// # with this program; if not, write to the Free Software Foundation, Inc.,
// # 675 Massachusetts Ave, Cambridge, MA 02139, USA.
// #
// # Correspondence concerning AIPS++ should be addressed as follows:
// #        Internet email: casa-feedback@nrao.edu.
// #        Postal address: AIPS++ Project Office
// #                        National Radio Astronomy Observatory
// #                        520 Edgemont Road
// #                        Charlottesville, VA 22903-2475 USA

#define BOOST_TEST_MODULE fits
#define BOOST_TEST_DYN_LINK

#include <casacore/fits/FITS/FITSKeywordUtil.h>

#include <casacore/casa/Arrays/ArrayLogical.h>
#include <casacore/casa/Arrays/ArrayMath.h>
#include <casacore/casa/Arrays/Cube.h>
#include <casacore/casa/Arrays/IPosition.h>
#include <casacore/casa/Arrays/Matrix.h>
#include <casacore/casa/Arrays/Vector.h>
#include <casacore/casa/Containers/Record.h>
#include <casacore/casa/Exceptions/Error.h>
#include <casacore/fits/FITS/fits.h>

#include <boost/test/unit_test.hpp>

#include <regex>
#include <string>

using casacore::ConstFitsKeywordList;
using casacore::FitsKeywordList;
using casacore::FITSKeywordUtil;
using casacore::IPosition;
using casacore::Matrix;
using casacore::Record;
using casacore::String;
using casacore::Vector;

namespace {

Matrix<double> makeMatrix() {
  Matrix<double> mat(3, 3);
  double value = 1.0;
  for (size_t col = 0; col < 3; ++col) {
    for (size_t row = 0; row < 3; ++row) {
      mat(row, col) = value++;
    }
  }
  return mat;
}

Vector<String> makeStringArray() {
  return Vector<String> sarray(2);
  sarray(0) = "Hello";
  sarray(1) = "World";
  return sarray;
}

// Converts a record to a FITS keyword list and reads it back into a record,
// ignoring the SIMPLE keyword that is added by makeKeywordList().
// Returns the result of addKeywords().
bool roundTrip(const Record& input, Record& output) {
  FitsKeywordList list = FITSKeywordUtil::makeKeywordList();
  const bool add_ok = FITSKeywordUtil::addKeywords(list, input);
  ConstFitsKeywordList list_ro(list);
  const Vector<String> ignore(1, "simple");
  BOOST_REQUIRE(FITSKeywordUtil::getKeywords(output, list_ro, ignore));
  return add_ok;
}

// Reads a keyword list (as written in a FITS header) into a record.
bool readKeywords(FitsKeywordList& keywords, Record& output) {
  keywords.end();
  ConstFitsKeywordList input(keywords);
  const Vector<String> ignore;
  return FITSKeywordUtil::getKeywords(output, input, ignore);
}

void checkFieldEqual(const Record& in, unsigned int in_field, const Record& out,
                     unsigned int out_field) {
  using namespace casacore;
  // Expected type conversions:
  // short -> int, uInt -> int, Array<Float> -> Array<Double>
  const DataType in_type = in.dataType(in_field);
  const DataType out_type = out.dataType(out_field);
  BOOST_CHECK(in_type == out_type || (in_type == TpShort && out_type == TpInt) ||
              (in_type == TpUInt && out_type == TpInt) ||
              (in_type == TpArrayFloat && out_type == TpArrayDouble));
  BOOST_CHECK_EQUAL(in.shape(in_field), out.shape(out_field));
  BOOST_CHECK_EQUAL(in.comment(in_field), out.comment(out_field));
  switch (in_type) {
    case TpBool:
      BOOST_CHECK_EQUAL(in.asBool(in_field), out.asBool(out_field));
      break;
    case TpUInt:
      BOOST_CHECK_EQUAL(int(in.asuInt(in_field)), out.asInt(out_field));
      break;
    case TpInt:
      BOOST_CHECK_EQUAL(in.asInt(in_field), out.asInt(out_field));
      break;
    case TpShort:
      BOOST_CHECK_EQUAL(int(in.asShort(in_field)), out.asInt(out_field));
      break;
    case TpFloat:
      BOOST_CHECK_EQUAL(in.asFloat(in_field), out.asFloat(out_field));
      break;
    case TpDouble:
      BOOST_CHECK_EQUAL(in.asDouble(in_field), out.asDouble(out_field));
      break;
    case TpString:
      BOOST_CHECK_EQUAL(in.asString(in_field), out.asString(out_field));
      break;
    case TpArrayBool:
      BOOST_CHECK(allEQ(in.asArrayBool(in_field), out.asArrayBool(out_field)));
      break;
    case TpArrayInt:
      BOOST_CHECK(allEQ(in.asArrayInt(in_field), out.asArrayInt(out_field)));
      break;
    case TpArrayFloat: {
      Array<double> in_array(in.shape(in_field));
      convertArray(in_array, in.asArrayFloat(in_field));
      BOOST_CHECK(allEQ(in_array, out.asArrayDouble(out_field)));
    } break;
    case TpArrayDouble:
      BOOST_CHECK(allEQ(in.asArrayDouble(in_field), out.asArrayDouble(out_field)));
      break;
    case TpArrayString:
      BOOST_CHECK(allEQ(in.asArrayString(in_field), out.asArrayString(out_field)));
      break;
    default:
      BOOST_ERROR("Unrecognized field data type");
  }
}

}  // namespace

BOOST_AUTO_TEST_SUITE(fits_keyword_util)

BOOST_AUTO_TEST_CASE(round_trip) {
  // Create a Record that will contain the value to be put into FITS keywords
  Record keywords;
  keywords.define("hello", 6.5);
  keywords.define("world", true);
  // long keywords are truncated to 8 characters
  keywords.define("alongname", short(-1));
  // other scalar types to round out the testing of the code
  keywords.define("a", static_cast<unsigned int>(10));
  keywords.define("b", int(-10));
  keywords.define("c", float(10.0));
  keywords.define("d", "I like dogs");
  // Array types
  Vector<bool> flags(2);
  flags(0) = false;
  flags(1) = true;
  keywords.define("flags", flags);
  // NAXIS generates the NAXIS keyword as well as NAXIS1 .. NAXISn
  const Vector<int> naxis{128, 64, 32, 16, 8};
  keywords.define("naxis", naxis);
  const Vector<float> tarray{1.0f, 2.0f, 3.0f};
  keywords.define("tarray", tarray);
  keywords.define("ma", makeMatrix());
  keywords.define("sarray", makeStringArray());

  // scalar fields can have comments
  keywords.setComment("hello", "A comment for HELLO");
  keywords.setComment("alongname", "This is truncated from ALONGNAME");

  // the CD-matrix keywords are special
  keywords.define("cd1_1", 1.0);
  keywords.define("cd1_2", 0.0);
  keywords.define("cd2_1", 0.0);
  keywords.define("cd2_2", 1.0);

  // addComment appends numbers to each comment to keep them unique.
  FITSKeywordUtil::addComment(keywords, "Comment created by testKeywordUtil.");
  FITSKeywordUtil::addComment(keywords, "Boring content, I agree!");
  // Multi-line comments are split at \n
  FITSKeywordUtil::addComment(
      keywords, "This comment will extend across\nmultiple lines.\nThree in this case.");
  // And add a HISTORY card - generally FITSHistoryUtil should be used
  FITSKeywordUtil::addHistory(keywords, "tFITSUtil");

  // Create a FitsKeywordList, containing only "SIMPLE=T", which is
  // necessary for all valid FITS files.
  FitsKeywordList native_list = FITSKeywordUtil::makeKeywordList();
  BOOST_REQUIRE(FITSKeywordUtil::addKeywords(native_list, keywords));

  // Fetch the keywords into another Record, suppressing "simple" and "world".
  Record new_keywords;
  Vector<String> ignore(2);
  ignore(0) = "world";
  ignore(1) = "simple";
  ConstFitsKeywordList native_list_ro(native_list);
  BOOST_REQUIRE(FITSKeywordUtil::getKeywords(new_keywords, native_list_ro, ignore));

  // Every field should be in new_keywords EXCEPT
  //   world, because we ignored it
  //   comment* and history* fields
  // and alongname will have been truncated to alongnam.
  for (unsigned int i = 0; i < keywords.nfields(); i++) {
    const String in_name = keywords.name(i);
    BOOST_TEST_CONTEXT("field " << in_name) {
      const String out_name = in_name == "alongname" ? String("alongnam") : in_name;
      const int out_field = new_keywords.fieldNumber(out_name);
      if (in_name == "world" || std::regex_search(in_name, std::regex("^comment")) ||
          std::regex_search(in_name, std::regex("^history"))) {
        continue;
      }
      BOOST_REQUIRE_GE(out_field, 0);
      checkFieldEqual(keywords, i, new_keywords, out_field);
    }
  }
  BOOST_CHECK_LT(new_keywords.fieldNumber("world"), 0);
}

BOOST_AUTO_TEST_CASE(remove_keywords) {
  Record keywords;
  keywords.define("tarray", Vector<double>{1.0, 2.0});
  keywords.define("tarray2", 3.0);
  keywords.define("other", 4.0);
  const Vector<String> remove(1, "tarray.*");
  FITSKeywordUtil::removeKeywords(keywords, remove);
  BOOST_CHECK_EQUAL(keywords.nfields(), 1u);
  BOOST_CHECK_GE(keywords.fieldNumber("other"), 0);
}

BOOST_AUTO_TEST_CASE(tdim) {
  IPosition ipos;
  String tdim("(128,4,2)");
  BOOST_REQUIRE(FITSKeywordUtil::fromTDIM(ipos, tdim));
  BOOST_CHECK_EQUAL(ipos, IPosition(3, 128, 4, 2));

  ipos = IPosition(4, 512, 128, 4, 2);
  BOOST_REQUIRE(FITSKeywordUtil::toTDIM(tdim, ipos));
  BOOST_CHECK_EQUAL(tdim, "(512,128,4,2)");
}

BOOST_AUTO_TEST_CASE(long_string_is_truncated) {
  // String keyword value longer than 68 characters - truncated with SEVERE error
  Record keywords;
  keywords.define(
      "longstr",
      "This is a long string keyword value that will be truncated at 68 characters in length");
  Record result;
  BOOST_CHECK(!roundTrip(keywords, result));
  BOOST_CHECK_EQUAL(result.asString("longstr").length(), 68u);
}

BOOST_AUTO_TEST_CASE(illegal_scalar_type_is_ignored) {
  Record keywords;
  keywords.define("cplxkey", casacore::Complex(1.0));
  Record result;
  BOOST_CHECK(!roundTrip(keywords, result));
  BOOST_CHECK_LT(result.fieldNumber("cplxkey"), 0);
}

BOOST_AUTO_TEST_CASE(too_many_dimensions) {
  casacore::Cube<int> cube(1, 2, 3);
  cube = 1;
  Record keywords;
  keywords.define("c", cube);
  Record result;
  BOOST_CHECK(!roundTrip(keywords, result));
  BOOST_CHECK_EQUAL(result.shape("c"), IPosition(1, 6));
}

BOOST_AUTO_TEST_CASE(matrix_name_too_long) {
  // Max of 2 chars for a matrix name
  Record keywords;
  keywords.define("mat", makeMatrix());
  Record result;
  BOOST_CHECK(!roundTrip(keywords, result));
  BOOST_CHECK_GT(result.nfields(), 0u);
  // all fields should not contain "mat" but should contain "ma"
  for (unsigned int i = 0; i < result.nfields(); i++) {
    const String name = result.name(i);
    BOOST_CHECK(!std::regex_search(name, std::regex("^mat")));
    BOOST_CHECK(std::regex_search(name, std::regex("^ma")));
  }
}

BOOST_AUTO_TEST_CASE(array_name_too_long) {
  // Max of 8 chars including number of elements
  Record keywords;
  keywords.define("sarrayname", makeStringArray());
  Record result;
  BOOST_CHECK(!roundTrip(keywords, result));
  BOOST_CHECK_EQUAL(result.nfields(), 1u);
  BOOST_CHECK_GE(result.fieldNumber("sarrayn"), 0);
}

BOOST_AUTO_TEST_CASE(illegal_array_type) {
  Vector<casacore::Complex> cvec(1);
  cvec = 1.0;
  Record keywords;
  keywords.define("cvec", cvec);
  Record result;
  BOOST_CHECK(!roundTrip(keywords, result));
  BOOST_CHECK_EQUAL(result.nfields(), 0u);
}

BOOST_AUTO_TEST_CASE(illegal_record_type) {
  // not a scalar or an array - i.e. another record
  Record keywords;
  keywords.defineRecord("rec", Record());
  Record result;
  BOOST_CHECK(!roundTrip(keywords, result));
  BOOST_CHECK_EQUAL(result.nfields(), 0u);
}

BOOST_AUTO_TEST_CASE(modern_matrix_keywords) {
  FitsKeywordList keywords;
  keywords.mk("PC1_1", 1.0);
  keywords.mk("PC1_2", 2.0);
  keywords.mk("PC2_1", 3.0);
  keywords.mk("PC2_2", 4.0);
  Record result;
  BOOST_REQUIRE(readKeywords(keywords, result));
  BOOST_REQUIRE_EQUAL(result.nfields(), 1u);
  BOOST_REQUIRE_EQUAL(result.dataType("pc"), casacore::TpArrayDouble);
  const Matrix<double> pc(result.asArrayDouble("pc"));
  BOOST_REQUIRE_EQUAL(pc.shape(), IPosition(2, 2, 2));
  BOOST_CHECK_EQUAL(pc(0, 0), 1.0);
  BOOST_CHECK_EQUAL(pc(0, 1), 2.0);
  BOOST_CHECK_EQUAL(pc(1, 0), 3.0);
  BOOST_CHECK_EQUAL(pc(1, 1), 4.0);
}

// Regression test: keywords such as the FITS-IDI keywords NO_BAND, NO_STKD and
// NO_IF match the matrix keyword pattern, but have no row/column number. They
// used to throw std::out_of_range and must be read as scalar keywords.
BOOST_AUTO_TEST_CASE(underscore_keywords_without_indices) {
  FitsKeywordList keywords;
  keywords.mk("NO_BAND", 1);
  keywords.mk("NO_STKD", 2);
  keywords.mk("NO_IF", 3);
  Record result;
  BOOST_REQUIRE(readKeywords(keywords, result));
  BOOST_CHECK_EQUAL(result.nfields(), 3u);
  BOOST_REQUIRE_EQUAL(result.dataType("no_band"), casacore::TpInt);
  BOOST_REQUIRE_EQUAL(result.dataType("no_stkd"), casacore::TpInt);
  BOOST_REQUIRE_EQUAL(result.dataType("no_if"), casacore::TpInt);
  BOOST_CHECK_EQUAL(result.asInt("no_band"), 1);
  BOOST_CHECK_EQUAL(result.asInt("no_stkd"), 2);
  BOOST_CHECK_EQUAL(result.asInt("no_if"), 3);
}

BOOST_AUTO_TEST_CASE(single_underscore_keyword) {
  // The exact case from bug report #1568
  FitsKeywordList keywords;
  keywords.mk("NO_BAND", 1);
  Record result;
  bool ok = false;
  BOOST_CHECK_NO_THROW(ok = readKeywords(keywords, result));
  BOOST_CHECK(ok);
  BOOST_CHECK_EQUAL(result.nfields(), 1u);
}

BOOST_AUTO_TEST_CASE(matrix_keyword_without_column) {
  // A row number but no column number is an illegal matrix keyword.
  FitsKeywordList keywords;
  keywords.mk("PC1_", 1.0);
  Record result;
  BOOST_CHECK_THROW(readKeywords(keywords, result), casacore::AipsError);
}

BOOST_AUTO_TEST_SUITE_END()
