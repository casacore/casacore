#include <casacore/scimath/Fitting/LSQFit.h>
#include <casacore/casa/Arrays/Matrix.h>
#include <casacore/casa/Arrays/Vector.h>
#include <casacore/casa/Containers/Record.h>
#include <casacore/casa/Exceptions/Error.h>
#include <casacore/casa/IO/AipsIO.h>
#include <casacore/casa/IO/MemoryIO.h>

#include <boost/test/unit_test.hpp>

#include <memory>
#include <string>

using namespace casacore;

namespace {

struct ConstrainedFit {
  LSQFit fit{2, 1};
  Record record;
  std::string error;

  ConstrainedFit() {
    const double constraint[] = {1, -1}, first[] = {1, 0}, second[] = {0, 1};
    BOOST_REQUIRE(fit.setConstraint(0, constraint, 0.0));
    fit.makeNorm(&first[0], 1.0, 1.0);
    fit.makeNorm(&second[0], 1.0, 3.0);
    BOOST_REQUIRE(fit.toRecord(error, record));
  }
};

void checkSolution(LSQFit &fit) {
  unsigned int rank;
  BOOST_REQUIRE(fit.invert(rank));
  double solution[2];
  fit.solve(solution);
  BOOST_CHECK_CLOSE(solution[0], 2.0, 1e-10);
  BOOST_CHECK_CLOSE(solution[1], 2.0, 1e-10);
}

void checkStreamError(unsigned int nun, unsigned int ncon, unsigned int count,
                      unsigned int available, const std::string &expected) {
  AipsIO stream(std::make_shared<MemoryIO>());
  stream.putstart("lfit", 1);
  stream << 0u << nun << ncon << 1e-12 << 1e-3 << 1.0 << 0u << 0u;
  stream << false << false << true << count;
  for (unsigned int i = 0; i < available; ++i) stream << 0.0;
  stream.putend();
  stream.setpos(0);
  LSQFit fit;
  try {
    fit.fromAipsIO(stream);
    BOOST_FAIL("Accepted an invalid constraint count");
  } catch (const AipsError &ex) {
    BOOST_CHECK_EQUAL(ex.getMesg(), expected);
  }
}

}  // namespace

BOOST_FIXTURE_TEST_CASE(record_round_trip, ConstrainedFit) {
  BOOST_CHECK_EQUAL(record.asArrayDouble("constr").nelements(), 2u);
  LSQFit loaded;
  BOOST_REQUIRE(loaded.fromRecord(error, record));
  checkSolution(loaded);
}

BOOST_FIXTURE_TEST_CASE(legacy_record, ConstrainedFit) {
  record.define("constr", Vector<double>({1, -1, 0}));
  LSQFit loaded;
  BOOST_REQUIRE(loaded.fromRecord(error, record));
  checkSolution(loaded);
}

BOOST_FIXTURE_TEST_CASE(record_count, ConstrainedFit) {
  for (unsigned int count : {1u, 4u, 9u}) {
    record.define("constr", Vector<double>(count, 0.0));
    LSQFit loaded;
    error.clear();
    BOOST_CHECK(!loaded.fromRecord(error, record));
    const std::string expected =
        "Fitting record has " + std::to_string(count) + " constraint coefficients, 2 needed";
    BOOST_CHECK_EQUAL(error, expected);
  }
}

BOOST_FIXTURE_TEST_CASE(record_shape_before_copy, ConstrainedFit) {
  record.define("constr", Matrix<double>(2, 2, 0.0));
  LSQFit loaded;
  bool accepted = true;
  BOOST_CHECK_NO_THROW(accepted = loaded.fromRecord(error, record));
  BOOST_CHECK(!accepted);
  BOOST_CHECK_EQUAL(error, "Fitting record has 4 constraint coefficients, 2 needed");
}

BOOST_FIXTURE_TEST_CASE(record_type, ConstrainedFit) {
  record.removeField("constr");
  record.define("constr", Vector<int>({1, -1}));
  LSQFit loaded;
  BOOST_CHECK(!loaded.fromRecord(error, record));
  BOOST_CHECK_EQUAL(error, "Field constr of the fitting record is not a double array");
}

BOOST_FIXTURE_TEST_CASE(stream_round_trip, ConstrainedFit) {
  AipsIO stream(std::make_shared<MemoryIO>());
  fit.toAipsIO(stream);
  BOOST_CHECK_EQUAL(stream.getpos(), 193);
  stream.setpos(0);
  LSQFit loaded;
  loaded.fromAipsIO(stream);
  checkSolution(loaded);
}

BOOST_AUTO_TEST_CASE(legacy_stream) {
  static const char master[] =
      "\xbe\xbe\xbe\xbe\x00\x00\x00\xc5\x00\x00\x00\x04\x6c\x66\x69\x74"
      "\x00\x00\x00\x01\x00\x00\x00\x00\x00\x00\x00\x02\x00\x00\x00\x01"
      "\x3d\x71\x97\x99\x81\x2d\xea\x11\x3f\x50\x62\x4d\xd2\xf1\xa9\xfc"
      "\x3f\xf0\x00\x00\x00\x00\x00\x00\x00\x00\x00\x03\x00\x00\x00\x00"
      "\x01\x00\x00\x00\x02\x01\x00\x00\x00\x03\x3f\xf0\x00\x00\x00\x00"
      "\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x3f\xf0\x00\x00\x00\x00"
      "\x00\x00\x00\x01\x00\x00\x00\x03\x3f\xf0\x00\x00\x00\x00\x00\x00"
      "\xbf\xf0\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00"
      "\x01\x00\x00\x00\x03\x3f\xf0\x00\x00\x00\x00\x00\x00\x40\x08\x00"
      "\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x01\x00\x00"
      "\x00\x04\x40\x00\x00\x00\x00\x00\x00\x00\x40\x00\x00\x00\x00\x00"
      "\x00\x00\x40\x24\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00"
      "\x00\x00\x00\x00\x00\x00\x00\x00\x00";
  AipsIO stream(std::make_shared<MemoryIO>(master, sizeof(master) - 1));
  LSQFit loaded;
  loaded.fromAipsIO(stream);
  checkSolution(loaded);
}

BOOST_AUTO_TEST_CASE(legacy_stream_two_constraints) {
  AipsIO stream(std::make_shared<MemoryIO>());
  stream.putstart("lfit", 1);
  stream << 0u << 2u << 2u << 1e-12 << 1e-3 << 1.0 << 4u << 0u;
  stream << true << 2u << true << 3u << 1.0 << 0.0 << 1.0;
  stream << false << true << 8u << 1.0 << -1.0 << 2.0 << 3.0;
  stream << 0.0 << 0.0 << 0.0 << 0.0;
  stream << true << 4u << 1.0 << 3.0 << 0.0 << 10.0;
  stream << true << 4u << 2.0 << 2.0 << 10.0 << 0.0;
  stream << false << false << false << false << false << false << false;
  stream.putend();
  stream.setpos(0);

  LSQFit loaded;
  loaded.fromAipsIO(stream);
  Record record;
  std::string error;
  BOOST_REQUIRE(loaded.toRecord(error, record));
  const auto &coefficients = record.asArrayDouble("constr");
  const Vector<double> expected{1, -1, 2, 3};
  BOOST_CHECK_EQUAL_COLLECTIONS(coefficients.begin(), coefficients.end(), expected.begin(),
                                expected.end());
  checkSolution(loaded);
}

BOOST_AUTO_TEST_CASE(stream_count_before_read) {
  for (unsigned int available : {9u, 2u})
    checkStreamError(2, 1, 9, available,
                     "LSQFit::fromAipsIO: 9 constraint coefficients in stream, 2 expected");
}

BOOST_AUTO_TEST_CASE(stream_count_overflow) {
  checkStreamError(3, 65535, 65534, 0,
                   "LSQFit::fromAipsIO: 65534 constraint coefficients in stream, 196605 expected");
  checkStreamError(131072, 32768, 0, 0, "LSQFit::fromAipsIO: constraint count exceeds 32 bits");
}

BOOST_FIXTURE_TEST_CASE(stream_overflow_preserves_state, ConstrainedFit) {
  AipsIO stream(std::make_shared<MemoryIO>());
  stream.putstart("lfit", 1);
  stream << 1u << 131072u << 32768u;
  stream.putend();
  stream.setpos(0);
  BOOST_REQUIRE_THROW(fit.fromAipsIO(stream), AipsError);
  Record after;
  BOOST_REQUIRE(fit.toRecord(error, after));
  BOOST_REQUIRE_EQUAL(after.asInt("state"), record.asInt("state"));
  checkSolution(fit);
}

BOOST_FIXTURE_TEST_CASE(record_count_overflow, ConstrainedFit) {
  record.define("nun", 131072);
  record.define("ncon", 32768);
  LSQFit loaded;
  BOOST_CHECK(!loaded.fromRecord(error, record));
  BOOST_CHECK_EQUAL(error, "Invalid fitting record constraint dimensions");
}

BOOST_FIXTURE_TEST_CASE(record_count_two_constraints, ConstrainedFit) {
  record.define("ncon", 2);
  for (unsigned int count : {3u, 5u, 6u, 7u}) {
    record.define("constr", Vector<double>(count, 0.0));
    LSQFit loaded;
    error.clear();
    BOOST_CHECK(!loaded.fromRecord(error, record));
    const std::string expected =
        "Fitting record has " + std::to_string(count) + " constraint coefficients, 4 needed";
    BOOST_CHECK_EQUAL(error, expected);
  }
}

BOOST_AUTO_TEST_CASE(stream_count_two_constraints) {
  checkStreamError(2, 2, 5, 5,
                   "LSQFit::fromAipsIO: 5 constraint coefficients in stream, 4 expected");
}

BOOST_AUTO_TEST_CASE(large_fit_round_trip) {
  LSQFit fit(2, 65536);
  Record record;
  std::string error;
  BOOST_REQUIRE(fit.toRecord(error, record));
  BOOST_CHECK_EQUAL(record.asArrayDouble("constr").nelements(), 131072u);
  LSQFit fromRecord;
  BOOST_REQUIRE(fromRecord.fromRecord(error, record));
  BOOST_CHECK_EQUAL(fromRecord.nConstraints(), 65536u);
  AipsIO stream(std::make_shared<MemoryIO>());
  fit.toAipsIO(stream);
  stream.setpos(0);
  LSQFit fromStream;
  fromStream.fromAipsIO(stream);
  BOOST_CHECK_EQUAL(fromStream.nConstraints(), 65536u);
}

BOOST_AUTO_TEST_CASE(stream_large_legacy_count_ending_early) {
  checkStreamError(1, 65535, 4294901760u, 0,
                   "MemoryIO::read - incorrect number of bytes read:  \n"
                   "  size=524280, used=71, pos=71, left=0");
  checkStreamError(1, 65535, 4294901760u, 65535,
                   "MemoryIO::read - incorrect number of bytes read:  \n"
                   "  size=8, used=524351, pos=524351, left=0");
}

BOOST_AUTO_TEST_CASE(record_reused_without_constraints) {
  Record record;
  std::string error;
  LSQFit constrained(2, 1), plain(2);
  BOOST_REQUIRE(constrained.toRecord(error, record));
  BOOST_REQUIRE(plain.toRecord(error, record));
  BOOST_CHECK_EQUAL(record.asArrayDouble("constr").nelements(), 0u);
  LSQFit loaded;
  BOOST_REQUIRE(loaded.fromRecord(error, record));
  BOOST_CHECK_EQUAL(loaded.nConstraints(), 0u);
  record.removeField("constr");
  BOOST_CHECK(loaded.fromRecord(error, record));
}

BOOST_AUTO_TEST_CASE(fixed_record_without_constraints) {
  Record record;
  std::string error;
  BOOST_REQUIRE(LSQFit(2, 1).toRecord(error, record));
  Record fixed(record.description());
  BOOST_REQUIRE(LSQFit(2).toRecord(error, fixed));
  BOOST_CHECK_EQUAL(fixed.asArrayDouble("constr").nelements(), 0u);
  LSQFit loaded;
  BOOST_REQUIRE(loaded.fromRecord(error, fixed));
  BOOST_CHECK_EQUAL(loaded.nUnknowns(), 2u);
  BOOST_CHECK_EQUAL(loaded.nConstraints(), 0u);
}
