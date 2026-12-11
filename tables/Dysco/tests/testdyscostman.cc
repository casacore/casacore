#include <boost/test/unit_test.hpp>
#include <boost/filesystem/operations.hpp>
#include <boost/filesystem/directory.hpp>

#include <casacore/tables/Tables/ArrayColumn.h>
#include <casacore/tables/Tables/Table.h>
#include <casacore/tables/Tables/TableDesc.h>
#include <casacore/tables/Tables/SetupNewTab.h>
#include <casacore/tables/Tables/ArrColDesc.h>
#include <casacore/tables/Tables/ScaColDesc.h>

#include "../dyscostman.h"

using namespace casacore;
using namespace dyscostman;

BOOST_AUTO_TEST_SUITE(dyscostman)

casacore::Record GetDyscoSpec() {
  casacore::Record dyscoSpec;
  dyscoSpec.define("distribution", "TruncatedGaussian");
  dyscoSpec.define("normalization", "AF");
  dyscoSpec.define("distributionTruncation", 2.0);
  dyscoSpec.define("dataBitCount", 10);
  dyscoSpec.define("weightBitCount", 12);
  return dyscoSpec;
}

struct TestTableFixture {
  /**
   * @param secondColumn If true, a second Dysco column "MODEL_DATA" is bound
   * to the same storage manager, but no data is written to it.
   */
  explicit TestTableFixture(size_t nAnt, size_t nTimesteps = 2, bool readBeforeClose = false,
                            bool secondColumn = false) {
    casacore::TableDesc tableDesc;
    IPosition shape(2, 1, 1);
    casacore::ArrayColumnDesc<casacore::Complex> columnDesc("DATA", "", "DyscoStMan", "", shape);
    columnDesc.setOptions(casacore::ColumnDesc::Direct | casacore::ColumnDesc::FixedShape);
    casacore::ScalarColumnDesc<int> ant1Desc("ANTENNA1"), ant2Desc("ANTENNA2"),
        fieldDesc("FIELD_ID"), dataDescIdDesc("DATA_DESC_ID");
    casacore::ScalarColumnDesc<double> timeDesc("TIME");
    tableDesc.addColumn(columnDesc);
    if (secondColumn) {
      casacore::ArrayColumnDesc<casacore::Complex> modelDesc("MODEL_DATA", "", "DyscoStMan", "",
                                                             shape);
      modelDesc.setOptions(casacore::ColumnDesc::Direct | casacore::ColumnDesc::FixedShape);
      tableDesc.addColumn(modelDesc);
    }
    tableDesc.addColumn(ant1Desc);
    tableDesc.addColumn(ant2Desc);
    tableDesc.addColumn(fieldDesc);
    tableDesc.addColumn(dataDescIdDesc);
    tableDesc.addColumn(timeDesc);
    casacore::SetupNewTable setupNewTable("TestTable", tableDesc, casacore::Table::New);

    register_dyscostman();
    DataManagerCtor dyscoConstructor = DataManager::getCtor("DyscoStMan");
    std::unique_ptr<DataManager> dysco(dyscoConstructor("DATA_dm", GetDyscoSpec()));
    setupNewTable.bindColumn("DATA", *dysco);
    if (secondColumn) setupNewTable.bindColumn("MODEL_DATA", *dysco);
    casacore::Table newTable(setupNewTable);

    size_t a1 = 0, a2 = 1;
    double time = 10.0;
    const size_t nRow = nTimesteps * nAnt * (nAnt - 1) / 2;
    newTable.addRow(nRow);
    casacore::ScalarColumn<int> a1Col(newTable, "ANTENNA1"), a2Col(newTable, "ANTENNA2"),
        fieldCol(newTable, "FIELD_ID"), dataDescIdCol(newTable, "DATA_DESC_ID");
    casacore::ScalarColumn<double> timeCol(newTable, "TIME");
    for (size_t i = 0; i != nRow; ++i) {
      a1Col.put(i, a1);
      a2Col.put(i, a2);
      fieldCol.put(i, 0);
      dataDescIdCol.put(i, 0);
      timeCol.put(i, time);
      a2++;
      if (a2 == nAnt) {
        ++a1;
        a2 = a1 + 1;
        if (a2 == nAnt) {
          a1 = 0;
          a2 = 1;
          ++time;
        }
      }
    }

    casacore::ArrayColumn<casacore::Complex> dataCol(newTable, "DATA");
    for (size_t i = 0; i != nRow; ++i) {
      casacore::Array<casacore::Complex> arr(shape);
      *arr.cbegin() = i;
      dataCol.put(i, arr);
    }
    if (readBeforeClose) {
      for (size_t i = 0; i != nRow; ++i) {
        BOOST_CHECK_CLOSE_FRACTION((*dataCol(i).cbegin()).real(), float(i), 1e-4);
      }
    }
  }
  ~TestTableFixture() { boost::filesystem::remove_all("TestTable"); }
};

BOOST_AUTO_TEST_CASE(spec) {
  DyscoStMan dysco(8, 12);
  Record spec = dysco.dataManagerSpec();
  BOOST_CHECK_EQUAL(spec.asInt("dataBitCount"), 8);
  BOOST_CHECK_EQUAL(spec.asInt("weightBitCount"), 12);
}

BOOST_AUTO_TEST_CASE(name) {
  DyscoStMan dysco1(8, 12, "withparameters");
  BOOST_CHECK_EQUAL(dysco1.dataManagerType(), "DyscoStMan");
  BOOST_CHECK_EQUAL(dysco1.dataManagerName(), "withparameters");

  DyscoStMan dysco2("testname", GetDyscoSpec());
  BOOST_CHECK_EQUAL(dysco2.dataManagerType(), "DyscoStMan");
  BOOST_CHECK_EQUAL(dysco2.dataManagerName(), "testname");

  std::unique_ptr<DataManager> dysco3(dysco2.clone());
  BOOST_CHECK_EQUAL(dysco3->dataManagerType(), "DyscoStMan");
  BOOST_CHECK_EQUAL(dysco3->dataManagerName(), "testname");

  register_dyscostman();
  DataManagerCtor dyscoConstructor = DataManager::getCtor("DyscoStMan");
  std::unique_ptr<DataManager> dysco4(dyscoConstructor("Constructed", GetDyscoSpec()));
  BOOST_CHECK_EQUAL(dysco4->dataManagerName(), "Constructed");

  TestTableFixture fixture(3);
  casacore::Table table("TestTable");
  casacore::ArrayColumn<casacore::Complex> dataCol(table, "DATA");
  DataManager* dm = table.findDataManager("DATA", true);
  BOOST_CHECK_EQUAL(dm->dataManagerName(), "DATA_dm");
}

BOOST_AUTO_TEST_CASE(makecolumn) {
  DyscoStMan dysco(8, 12, "mydysco");
  dysco.createDirArrColumn("DATA", casacore::DataType::TpComplex, "");
  dysco.createDirArrColumn("WEIGHT_SPECTRUM", casacore::DataType::TpFloat, "");
  dysco.createDirArrColumn("CORRECTED_DATA", casacore::DataType::TpComplex, "");
  dysco.createDirArrColumn("ANYTHING", casacore::DataType::TpComplex, "");
  BOOST_CHECK(true);
}

BOOST_AUTO_TEST_CASE(maketable) {
  size_t nAnt = 3;
  TestTableFixture fixture(nAnt);

  casacore::Table table("TestTable");
  casacore::ArrayColumn<casacore::Complex> dataCol(table, "DATA");
  for (size_t i = 0; i != table.nrow(); ++i) {
    BOOST_CHECK_CLOSE_FRACTION((*dataCol(i).cbegin()).real(), float(i), 1e-4);
  }
}

BOOST_AUTO_TEST_CASE(single_timestep) {
  // A measurement set with only one timestep never triggers the detection of
  // the time block size during writing, so it has to be determined when the
  // storage manager is closed.
  const size_t nAnt = 4;
  TestTableFixture fixture(nAnt, 1);

  casacore::Table table("TestTable");
  BOOST_REQUIRE_EQUAL(table.nrow(), nAnt * (nAnt - 1) / 2);
  casacore::ArrayColumn<casacore::Complex> dataCol(table, "DATA");
  for (size_t i = 0; i != table.nrow(); ++i) {
    // With more than 3 antennas, the 10-bit compression is no longer
    // near-lossless for these values, hence the larger tolerance.
    BOOST_CHECK_CLOSE_FRACTION((*dataCol(i).cbegin()).real(), float(i), 1e-2);
  }
}

BOOST_AUTO_TEST_CASE(single_timestep_read_before_close) {
  // Rows of the first time block should be readable in the same session that
  // wrote them, i.e. before the block size is known.
  const size_t nAnt = 3;
  TestTableFixture fixture(nAnt, 1, true);
  casacore::Table table("TestTable");
  casacore::ArrayColumn<casacore::Complex> dataCol(table, "DATA");
  for (size_t i = 0; i != table.nrow(); ++i) {
    BOOST_CHECK_CLOSE_FRACTION((*dataCol(i).cbegin()).real(), float(i), 1e-4);
  }
}

BOOST_AUTO_TEST_CASE(single_timestep_unwritten_second_column) {
  // Only DATA is written; MODEL_DATA, which follows it inside each block, is
  // not. The file must still contain a complete block so that DATA can be
  // read back after reopening.
  const size_t nAnt = 3;
  TestTableFixture fixture(nAnt, 1, false, true);
  casacore::Table table("TestTable");
  casacore::ArrayColumn<casacore::Complex> dataCol(table, "DATA");
  casacore::ArrayColumn<casacore::Complex> modelCol(table, "MODEL_DATA");
  for (size_t i = 0; i != table.nrow(); ++i) {
    BOOST_CHECK_CLOSE_FRACTION((*dataCol(i).cbegin()).real(), float(i), 1e-4);
    BOOST_CHECK_EQUAL(*modelCol(i).cbegin(), casacore::Complex(0.0, 0.0));
  }
}

BOOST_AUTO_TEST_CASE(multiple_timesteps_unwritten_second_column) {
  // Same situation for the last block of a multi-timestep table. Many
  // timesteps are used so that the encoding threads write blocks out of
  // order. Values grow large here, so the tolerance accounts for the lossy
  // compression.
  const size_t nAnt = 3;
  TestTableFixture fixture(nAnt, 200, false, true);
  casacore::Table table("TestTable");
  casacore::ArrayColumn<casacore::Complex> dataCol(table, "DATA");
  casacore::ArrayColumn<casacore::Complex> modelCol(table, "MODEL_DATA");
  for (size_t i = 0; i != table.nrow(); ++i) {
    BOOST_CHECK_CLOSE_FRACTION((*dataCol(i).cbegin()).real(), float(i), 1e-2);
    BOOST_CHECK_EQUAL(*modelCol(i).cbegin(), casacore::Complex(0.0, 0.0));
  }
}

BOOST_AUTO_TEST_CASE(read_past_end, *boost::unit_test::disabled()) {
  /**
   * While reading past the end of a file might seem wrong in any case, it can
   * happen that a user reads a line that was not stored yet in the particular
   * column, but which does exist in the table. DP3 may do this.
   *
   * However, when Casacore is compiled in debug mode, an assert fails when
   * trying to write past the end of the table -- hence this test is disabled.
   */
  size_t nAnt = 3;
  TestTableFixture fixture(nAnt);

  casacore::Table table("TestTable");
  casacore::ArrayColumn<casacore::Complex> dataCol(table, "DATA");
  for (size_t i = table.nrow(); i != table.nrow() * 2; ++i) {
    BOOST_CHECK_CLOSE_FRACTION((*dataCol(i).cbegin()).real(), 0.0, 1e-4);
  }
}

BOOST_AUTO_TEST_CASE(readonly) {
  size_t nAnt = 3;
  TestTableFixture fixture(nAnt);

  boost::filesystem::directory_iterator end_itr;

  for (boost::filesystem::directory_iterator itr("TestTable/"); itr != end_itr; ++itr) {
    if (boost::filesystem::is_regular_file(itr->path())) {
      boost::filesystem::permissions(
          itr->path(), boost::filesystem::others_read | boost::filesystem::owner_read);
    }
  }
  casacore::Table table("TestTable");
  casacore::ArrayColumn<casacore::Complex> dataCol(table, "DATA");
  for (size_t i = 0; i != table.nrow(); ++i) {
    BOOST_CHECK_CLOSE_FRACTION((*dataCol(i).cbegin()).real(), float(i), 1e-4);
  }
}

BOOST_AUTO_TEST_SUITE_END()
