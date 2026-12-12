// # FITSIDItoMS.cc: Convert a FITS-IDI binary table to an AIPS++ Table.
// # Copyright (C) 1994,1995,1996,1997,1998,1999,2000,2001,2002,2003
// # Associated Universities, Inc. Washington DC, USA.
// #
// # This program is free software; you can redistribute it and/or modify
// # it under the terms of the GNU General Public License as published by
// # the Free Software Foundation; either version 2 of the License, or
// # (at your option) any later version.
// #
// # This program is distributed in the hope that it will be useful,
// # but WITHOUT ANY WARRANTY; without even the implied warranty of
// # MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
// # GNU General Public License for more details.
// #
// # You should have received a copy of the GNU General Public License
// # along with this program; if not, write to the Free Software
// # Foundation, Inc., 675 Mass Ave, Cambridge, MA 02139, USA.
// #
// # Correspondence concerning AIPS++ should be addressed as follows:
// #        Internet email: casa-feedback@nrao.edu.
// #        Postal address: AIPS++ Project Office
// #                        National Radio Astronomy Observatory
// #                        520 Edgemont Road
// #                        Charlottesville, VA 22903-2475 USA

#include <optional>
#include <casacore/casa/BasicSL/String.h>
#include <string>

#include <casacore/msfits/MSFits/FitsIDItoMS.h>
#include <casacore/casa/IO/ArrayIO.h>
#include <casacore/casa/Arrays/ArrayLogical.h>
#include <casacore/casa/Arrays/ArrayMath.h>
#include <casacore/casa/Arrays/ArrayPartMath.h>
#include <casacore/casa/Arrays/ArrayUtil.h>
#include <casacore/casa/Arrays/Cube.h>
#include <casacore/casa/Arrays/IPosition.h>
#include <casacore/casa/Arrays/Matrix.h>
#include <casacore/casa/Arrays/MatrixMath.h>
#include <casacore/casa/Arrays/Vector.h>
#include <casacore/casa/Arrays/Slice.h>
#include <casacore/casa/Containers/Record.h>
#include <casacore/casa/Exceptions/Error.h>
#include <casacore/fits/FITS/fitsio.h>
#include <casacore/casa/Logging/LogOrigin.h>
#include <casacore/casa/BasicSL/Constants.h>
#include <casacore/casa/BasicMath/Math.h>

#include <casacore/casa/OS/Directory.h>

#include <casacore/ms/MeasurementSets/MeasurementSet.h>
#include <casacore/ms/MeasurementSets/MSAntennaColumns.h>
#include <casacore/ms/MeasurementSets/MSColumns.h>
#include <casacore/ms/MeasurementSets/MSDataDescColumns.h>
#include <casacore/ms/MeasurementSets/MSFeedColumns.h>
#include <casacore/ms/MeasurementSets/MSFieldColumns.h>
#include <casacore/ms/MeasurementSets/MSHistoryColumns.h>
#include <casacore/ms/MeasurementSets/MSObsColumns.h>
#include <casacore/ms/MeasurementSets/MSPolColumns.h>
#include <casacore/ms/MeasurementSets/MSSpWindowColumns.h>
#include <casacore/ms/MeasurementSets/MSTileLayout.h>

#include <casacore/measures/TableMeasures/TableMeasValueDesc.h>
#include <casacore/measures/TableMeasures/TableMeasDesc.h>
#include <casacore/measures/TableMeasures/TableQuantumDesc.h>
#include <casacore/measures/Measures/MDirection.h>
#include <casacore/measures/Measures/MDoppler.h>
#include <casacore/measures/Measures/MEpoch.h>
#include <casacore/measures/Measures/MPosition.h>
#include <casacore/measures/Measures/MeasData.h>
#include <casacore/measures/Measures/Stokes.h>
#include <casacore/measures/Measures/MeasTable.h>

#include <casacore/tables/Tables/Table.h>
#include <casacore/tables/Tables/SetupNewTab.h>
#include <casacore/tables/Tables/ArrColDesc.h>
#include <casacore/tables/Tables/ScaColDesc.h>

#include <casacore/tables/Tables/TableRecord.h>
#include <casacore/tables/Tables/ArrayColumn.h>
#include <casacore/tables/Tables/ScalarColumn.h>
#include <casacore/tables/Tables/ColumnDesc.h>
#include <casacore/tables/DataMan/StManAipsIO.h>
#include <casacore/tables/DataMan/StandardStMan.h>
#include <casacore/tables/DataMan/IncrementalStMan.h>
#include <casacore/tables/DataMan/TiledShapeStMan.h>
#include <casacore/tables/Tables/RowCopier.h>
#include <casacore/tables/DataMan/TiledColumnStMan.h>

#include <casacore/tables/Tables/TableDesc.h>
#include <casacore/tables/Tables/TableInfo.h>
#include <casacore/tables/Tables/TableLock.h>

#include <casacore/casa/Utilities/Assert.h>
#include <casacore/casa/Utilities/Regex.h>
#include <casacore/casa/Utilities/GenSort.h>
#include <casacore/fits/FITS/FITSKeywordUtil.h>
#include <casacore/fits/FITS/FITSSpectralUtil.h>
#include <casacore/fits/FITS/FITSDateUtil.h>
#include <casacore/fits/FITS/BinTable.h>
#include <casacore/tables/LogTables/NewFile.h>
#include <casacore/casa/System/ProgressMeter.h>
#include <casacore/casa/sstream.h>
#include <casacore/casa/stdio.h>

#include <casacore/casa/OS/File.h>
#include <casacore/casa/Quanta/MVTime.h>

#include <casacore/casa/iomanip.h>

#include <casacore/scimath/Mathematics/FFTW.h>

namespace casacore {  // # NAMESPACE CASACORE - BEGIN

// local debug switch
int mydebug = 0;
#ifdef MYDEBUG
mydebug = 1;
#endif

// Returns the 0-based position of the key string in the map,
// which is a list of strings.  Looks for the "Which" occurrance
// of the key.
static int getIndex(Vector<std::string>& map, const std::string& key, unsigned int which = 0) {
  unsigned int count = 0;
  const unsigned int nMap = map.nelements();
  for (unsigned int i = 0; i < nMap; i++) {
    if (map(i) == key) {
      if (count == which) {
        return i;
      } else {
        count++;
      }
    }
  }
  return -1;
}

// Like getIndex, but only checks for containment, not exact identity
static int getIndexContains(Vector<std::string>& map, const std::string& key,
                            unsigned int which = 0) {
  unsigned int count = 0;
  const unsigned int nMap = map.nelements();
  for (unsigned int i = 0; i < nMap; i++) {
    if (StringContains(map(i), key)) {
      if (count == which) {
        return i;
      } else {
        count++;
      }
    }
  }
  return -1;
}

bool FITSIDItoMS1::firstMain = true;           // initialize the class variable firstMain
bool FITSIDItoMS1::firstSyscal = true;         // initialize the class variable firstSyscal
bool FITSIDItoMS1::firstWeather = true;        // initialize the class variable firstWeather
bool FITSIDItoMS1::firstGainCurve = true;      // initialize the class variable firstGainCurve
bool FITSIDItoMS1::firstPhaseCal = true;       // initialize the class variable firstPhaseCal
bool FITSIDItoMS1::firstEOP = true;            // initialize the class variable firstEOP
double FITSIDItoMS1::rdate = 0.;               // initialize the class variable rdate
std::string FITSIDItoMS1::array_p = "";        // initialize the class variable array_p
std::map<int, int> FITSIDItoMS1::antIdFromNo;  // initialize the class variable antIdFromNo
std::map<int, int> FITSIDItoMS1::digiLevels;   // initialize the class variable digiLevels
Vector<double> FITSIDItoMS1::effChBw;

//
// Constructor
//
FITSIDItoMS1::FITSIDItoMS1(FitsInput& fitsin, const std::string& correlat, const int& obsType,
                           const bool& initFirstMain, const float& vanVleck, const float& corVer)
    : BinaryTableExtension(fitsin),
      itsNrMSKs(10),
      itsMSKC(itsNrMSKs, " "),
      itsMSKN(itsNrMSKs, " "),
      itsMSKV(itsNrMSKs, " "),
      itsgotMSK(itsNrMSKs, false),
      /// infile_p(fitsin),
      itsObsType(obsType),
      itsCorrelat(correlat),
      itsCorVer(corVer),
      itsVanVleck(vanVleck),
      msc_p(nullptr) {
  itsLog = new LogIO();

  //
  // Get some things to remember.
  //
  int nfield = tfields();   // nr of fields in the FITS table
  itsNelem.resize(nfield);  // nrs of elements per field
  itsNelem = 0;
  itsIsArray.resize(nfield);  // array flags per field
  itsIsArray = false;         // assume scalar-type

  if (initFirstMain) {
    firstMain = true;
    firstSyscal = true;
    firstWeather = true;
    firstGainCurve = true;
    firstPhaseCal = true;
    firstEOP = true;
    weather_hasWater_p = false;
    weather_hasElectron_p = false;
    antIdFromNo.clear();
    digiLevels.clear();
    rdate = 0.;
    array_p = "";
  }

  //
  // Step 0: The mandatory and reserved FITS keywords have been read
  // and put into the data members by the BinaryTableExtension
  // constructor.
  //
  // Step 1: Now read the rest of the FITS keywords and put them
  // into the itsMSK... buffers (the ones with names like MSK*,
  // i.e. the MS-specific keywords) and into TableRecord itsKwSet
  // (the rest of the FITS keywords and EXTVER).
  //

  convertKeywords();

  if (itsCorrelat.length() == 0 && array_p == "VLBA") itsCorrelat = "VLBA";

  //
  // Step 1a: Read the table.info from the MSK table keywords TYPE,
  // SUBTYPE and README, and clear the relevant MSK buffer entries.
  //
  for (unsigned int ikey = 0; ikey < itsNrMSKs; ikey++) {
    if (itsgotMSK(ikey) && itsMSKC(ikey) == " ") {
      //
      // This is a table keyword.
      //
      if (itsMSKN(ikey) == "TYPE") {
        itsTableInfo.setType(itsMSKV(ikey));
      } else if (itsMSKN(ikey) == "SUBTYPE") {
        itsTableInfo.setSubType(itsMSKV(ikey));
      } else if (itsMSKN(ikey) == "README") {
        itsTableInfo.readmeAddLine(itsMSKV(ikey));
      }
      itsgotMSK(ikey) = false;
    }
  }

  //
  // Step 2: Convert the FITS field descriptions stored in the data
  // members, into TableColumn descriptions (part of itsTableDesc).
  // Also interpret the storage options contained in the MSKs (keys
  // UNIT, SHAPE and OPTIONS) and clear the relevant MSK buffer
  // entries.
  //

  describeColumns();

  //
  // Step 3: Convert the rest of the MSKs. The column-type keywords
  // are added to the TableColumn description and the table-type
  // ones are added to itsKwSet.
  //

  // convertMSKeywords();

  //
  // Step 3a: Move the table keywords from itsKwSet to itsTableDesc
  // and clean out itsKwSet.
  //
  itsTableDesc.rwKeywordSet().merge(itsKwSet, RecordInterface::RenameDuplicates);
  RecordDesc emptyDesc;
  itsKwSet.restructure(emptyDesc);

  //
  // Step 4: Create a single-row table, with the table
  // description just built. It will hold the "current" row and is
  // therefore called itsCurRowTab.
  //
  SetupNewTable newtab("", itsTableDesc, Table::Scratch);
  StManAipsIO stman;
  newtab.bindAll(stman);

  itsCurRowTab = Table(newtab, 1);

  // cout << "Created " << itsCurRowTab.tableName() << endl;

  std::string extname(FITSIDItoMS1::extname());
  RTrimInPlace(extname, ' ');

  if (extname != "UV_DATA") {
    //
    // Fill the one row of itsCurRowTab.
    //
    if (nrows() > 0) {
      //
      // Read the first row of the FITS table into memory.
      //
      read(1);
      //
      // Fill the single row in itsCurRowTab from memory.
      //
      fillRow();
    }
  }
}

void FITSIDItoMS1::fillRow() {
  //
  // Loop over each field.
  //
  for (int icol = 0; icol < tfields(); icol++) {
    //		and switch on the FITS type
    TableColumn tabcol(itsCurRowTab, icol);
    switch (field(icol).fieldtype()) {
      case FITS::LOGICAL: {
        FitsField<FitsLogical> thisfield = *(FitsField<FitsLogical>*)&field(icol);
        Vector<bool> vec(itsNelem(icol));
        for (int ie = 0; ie < itsNelem(icol); ie++) {
          vec(ie) = thisfield(ie);
        }
        if (itsIsArray(icol)) {
          ArrayColumn<bool> arrcol(tabcol);
          arrcol.put(0, vec.reform(tabcol.shapeColumn()));
        } else if (itsNelem(icol) == 1) {
          tabcol.putScalar(0, vec(0));
        }
      } break;

      case FITS::BIT: {
        FitsField<FitsBit> thisfield = *(FitsField<FitsBit>*)&field(icol);
        Vector<bool> vec(itsNelem(icol));
        for (unsigned int ie = 0; ie < field(icol).nelements(); ie++) {
          vec(ie) = (int(thisfield(ie)));
        }
        if (itsIsArray(icol)) {
          ArrayColumn<bool> arrcol(tabcol);
          arrcol.put(0, vec.reform(tabcol.shapeColumn()));
        } else if (itsNelem(icol) == 1) {
          tabcol.putScalar(0, vec(0));
        }
      } break;

      case FITS::BYTE: {
        FitsField<unsigned char> thisfield = *(FitsField<unsigned char>*)&field(icol);
        Vector<unsigned char> vec(itsNelem(icol));
        for (int ie = 0; ie < itsNelem(icol); ie++) {
          vec(ie) = thisfield(ie);
        }
        if (itsIsArray(icol)) {
          ArrayColumn<unsigned char> arrcol(tabcol);
          arrcol.put(0, vec.reform(tabcol.shapeColumn()));
        } else if (itsNelem(icol) == 1) {
          tabcol.putScalar(0, vec(0));
        }
      } break;

      case FITS::CHAR:
      case FITS::STRING: {
        FitsField<char> thisfield = *(FitsField<char>*)&field(icol);
        char* cptr = (char*)thisfield.data();
        unsigned int length = thisfield.nelements();
        if (itsIsArray(icol)) {
          //
          // Decode the string into a vector of strings.
          // Using whitespac,etc. as separator.
          //
          IPosition shp(tabcol.shapeColumn());
          unsigned int nr = shp.product();
          istringstream istr(std::string(cptr, length));
          Vector<std::string> vec;
          istr >> vec;
          ArrayColumn<std::string> arrcol(tabcol);
          if (vec.nelements() != nr) {
            //
            // Whitespace is too much; use newspace as separator.
            // First look for the true end (remove trailing blanks).
            // Remove leading and trailing [] if there.
            //
            while (length > 0 && (cptr[length - 1] == '\0' || cptr[length - 1] == ' ')) {
              length--;
            }
            if (length > 1 && cptr[0] == '[' && cptr[length - 1] == ']') {
              cptr++;
              length -= 2;
            }
            std::string str = std::string(cptr, length);
            Vector<std::string> strvec = stringToVector(str, '\n');
            vec.reference(strvec);
            if (vec.nelements() != nr) {
              cerr << "**Error: " << vec.nelements() << " values expected for column "
                   << tabcol.columnDesc().name() << ", found " << nr << endl;
              vec.resize(nr, true);
            }
          }
          arrcol.put(0, vec.reform(shp));
        } else {
          //
          // Look for the true end (remove trailing blanks).
          //
          while (length > 0 && (cptr[length - 1] == '\0' || cptr[length - 1] == ' ')) {
            length--;
          }
          std::string str = std::string(cptr, length);
          tabcol.putScalar(0, str);
        }
      } break;

      case FITS::SHORT: {
        FitsField<short> thisfield = *(FitsField<short>*)&field(icol);
        Vector<short> vec(itsNelem(icol));
        for (int ie = 0; ie < itsNelem(icol); ie++) {
          vec(ie) = thisfield(ie);
        }
        if (itsIsArray(icol)) {
          ArrayColumn<short> arrcol(tabcol);
          arrcol.put(0, vec.reform(tabcol.shapeColumn()));
        } else if (itsNelem(icol) == 1) {
          tabcol.putScalar(0, vec(0));
        }
      } break;

      case FITS::LONG: {
        FitsField<FitsLong> thisfield = *(FitsField<FitsLong>*)&field(icol);
        Vector<int> vec(itsNelem(icol));
        for (int ie = 0; ie < itsNelem(icol); ie++) {
          vec(ie) = (int)thisfield(ie);
        }
        if (itsIsArray(icol)) {
          ArrayColumn<int> arrcol(tabcol);
          arrcol.put(0, vec.reform(tabcol.shapeColumn()));
        } else if (itsNelem(icol) == 1) {
          tabcol.putScalar(0, vec(0));
        }
      } break;

      case FITS::FLOAT: {
        FitsField<float> thisfield = *(FitsField<float>*)&field(icol);
        Vector<float> vec(itsNelem(icol));
        for (int ie = 0; ie < itsNelem(icol); ie++) {
          vec(ie) = thisfield(ie);
        }
        if (itsIsArray(icol)) {
          ArrayColumn<float> arrcol(tabcol);
          arrcol.put(0, vec.reform(tabcol.shapeColumn()));
        } else if (itsNelem(icol) == 1) {
          tabcol.putScalar(0, vec(0));
        }
      } break;

      case FITS::DOUBLE: {
        FitsField<double> thisfield = *(FitsField<double>*)&field(icol);
        Vector<double> vec(itsNelem(icol));
        for (int ie = 0; ie < itsNelem(icol); ie++) {
          vec(ie) = thisfield(ie);
        }
        if (itsIsArray(icol)) {
          ArrayColumn<double> arrcol(tabcol);
          arrcol.put(0, vec.reform(tabcol.shapeColumn()));
        } else if (itsNelem(icol) == 1) {
          tabcol.putScalar(0, vec(0));
        }
      } break;

      case FITS::COMPLEX: {
        FitsField<Complex> thisfield = *(FitsField<Complex>*)&field(icol);
        Vector<Complex> vec(itsNelem(icol));
        for (int ie = 0; ie < itsNelem(icol); ie++) {
          vec(ie) = thisfield(ie);
        }
        if (itsIsArray(icol)) {
          ArrayColumn<Complex> arrcol(tabcol);
          arrcol.put(0, vec.reform(tabcol.shapeColumn()));
        } else if (itsNelem(icol) == 1) {
          tabcol.putScalar(0, vec(0));
        }
      } break;

      case FITS::DCOMPLEX: {
        FitsField<DComplex> thisfield = *(FitsField<DComplex>*)&field(icol);
        Vector<DComplex> vec(itsNelem(icol));
        for (int ie = 0; ie < itsNelem(icol); ie++) {
          vec(ie) = thisfield(ie);
        }
        if (itsIsArray(icol)) {
          ArrayColumn<DComplex> arrcol(tabcol);
          arrcol.put(0, vec.reform(tabcol.shapeColumn()));
        } else if (itsNelem(icol) == 1) {
          tabcol.putScalar(0, vec(0));
        }
      } break;

      case FITS::ICOMPLEX: {
        FitsField<IComplex> thisfield = *(FitsField<IComplex>*)&field(icol);
        Vector<DComplex> vec(itsNelem(icol));
        for (int ie = 0; ie < itsNelem(icol); ie++) {
          const IComplex& val = thisfield(ie);
          vec(ie) = DComplex(val.real(), val.imag());
        }
        if (itsIsArray(icol)) {
          ArrayColumn<DComplex> arrcol(tabcol);
          arrcol.put(0, vec.reform(tabcol.shapeColumn()));
        } else if (itsNelem(icol) == 1) {
          tabcol.putScalar(0, vec(0));
        }
      } break;

      default:
        // VADESC or NOVALUE (which shouldn't occur here
        cerr << "Error: unrecognized table data type for field " << icol << endl;
        cerr << "That should not have happened" << endl;
        continue;
    }  // end of loop over switch
  }  // end of loop over fields

  //
  // Loop over all virtual columns if necessary.
  //
  if (itsKwSet.nfields() > 0) {
    for (unsigned int icol = 0; icol < itsKwSet.nfields(); icol++) {
      TableColumn tabcol(itsCurRowTab, itsKwSet.name(icol));
      switch (itsKwSet.type(icol)) {
        case TpBool:
          tabcol.putScalar(0, itsKwSet.asBool(icol));
          break;
        case TpUChar:
          tabcol.putScalar(0, itsKwSet.asuChar(icol));
          break;
        case TpShort:
          tabcol.putScalar(0, itsKwSet.asShort(icol));
          break;
        case TpInt:
          tabcol.putScalar(0, itsKwSet.asInt(icol));
          break;
        case TpUInt:
          tabcol.putScalar(0, itsKwSet.asuInt(icol));
          break;
        case TpFloat:
          tabcol.putScalar(0, itsKwSet.asfloat(icol));
          break;
        case TpDouble:
          tabcol.putScalar(0, itsKwSet.asdouble(icol));
          break;
        case TpComplex:
          tabcol.putScalar(0, itsKwSet.asComplex(icol));
          break;
        case TpDComplex:
          tabcol.putScalar(0, itsKwSet.asDComplex(icol));
          break;
        case TpString:
          tabcol.putScalar(0, itsKwSet.asString(icol));
          break;
        default:
          throw(AipsError("Impossible virtual column type"));
          break;
      }
    }
  }
}

// The destructor

FITSIDItoMS1::~FITSIDItoMS1() {
  if (!msc_p) {
    delete msc_p;
  }
  delete itsLog;
}

Table FITSIDItoMS1::oldfullTable(const std::string& tabname) {
  //
  // Prepare for the creation of a new table with the name requested
  // and with the same table description as itsCurRowTab.
  //
  SetupNewTable newtab(tabname, getDescriptor(), Table::Scratch);

  int nRows = nrows();
  StandardStMan stanStMan(-nRows);
  newtab.bindAll(stanStMan);

  //
  // Create an empty table with the proper number of rows.
  //
  Table full(newtab, nrows());

  // cout << "OFT Creating " << full.tableName() << endl;

  //
  // Create a row copier that will repeatedly copy the current row
  // in the single-row table itsCurRowTab to the full-size table.
  //
  RowCopier rowcop(full, itsCurRowTab);

  //
  // Loop over all rows remaining.
  //
  for (int outrow = 0, infitsrow = currrow(); infitsrow < nrows(); outrow++, infitsrow++) {
    //
    // Copy the 0-th row from itsCurRowTab to the outrow-th row in
    // the full-sized table.
    //
    rowcop.copy(outrow, 0);
    //
    // Read the next input row, but don't read past the end of the
    // table.
    //
    if ((infitsrow + 1) < nrows()) {
      //
      // Read the next row.
      //
      read(1);
      //
      // Write it in itsCurRowTab.
      //
      fillRow();
    }
  }

  //
  // Construct the table.info.
  //
  TableInfo& info = full.tableInfo();
  info = itsTableInfo;

  return full;
}

const TableDesc& FITSIDItoMS1::getDescriptor() { return itsCurRowTab.tableDesc(); }

TableRecord& FITSIDItoMS1::getKeywords() { return itsCurRowTab.rwKeywordSet(); }

const Table& FITSIDItoMS1::thisRow() { return (itsCurRowTab); }

const Table& FITSIDItoMS1::nextRow() {
  //
  // Here, its user beware in reading past end of table i.e. just
  // the same way FITS works.
  //
  read(1);
  fillRow();
  return (itsCurRowTab);
}

//
// Convert part of the keywords in the FITS binary table extension
// header to a TableRecord (itsKwSet). MS-specific keywords, MSK...,
// are only scanned and buffered. They will be converted by
// convertMSKeywords().
//
void FITSIDItoMS1::convertKeywords() {
  ConstFitsKeywordList& kwl = kwlist();
  kwl.first();
  const FitsKeyword* kw;
  std::string kwname;

  //
  // Buffer for storing the MSK's, MS-specific FITS keywords.
  //
  unsigned int iMSK = 0;

  //
  // Loop through the FITS keyword list.
  //
  while ((kw = kwl.next())) {
    kwname = kw->name();

    if (!kw->isreserved()) {
      //
      // Non-reserved keyword:
      //

      //
      // Get the name of the keyword.
      // -- At present (1998, March 11) non-reserved FITS
      // keywords are not recognised as indexed. The index is
      // just considered part of the name. --
      //
      kwname = kw->name();

      //
      // If the name already occurs in itsKwSet, issue a warning
      // and overwrite the old keyword.
      //
      if (itsKwSet.isDefined(kwname)) {
        *itsLog << LogIO::WARN << "Duplicate keyword name : " << kwname
                << " most recent occurrance takes precedence" << LogIO::POST;
        itsKwSet.removeField(kwname);
      }

      //
      // Buffer the MS-specific keywords.
      //
      if (kwname.substr(0, 3) == "MSK") {
        iMSK = kwname.size() > 4 ? atoi(kwname.substr(4).c_str()) : 0;
        if (iMSK > 0) {
          if (iMSK > itsNrMSKs) {
            // Extend the MSK buffers with 10 elements.
            itsNrMSKs += 10;
            itsMSKC.resize(itsNrMSKs, true);
            itsMSKN.resize(itsNrMSKs, true);
            itsMSKV.resize(itsNrMSKs, true);
            itsgotMSK.resize(itsNrMSKs, true);
            for (unsigned int ikey = iMSK - 1; ikey < itsNrMSKs; ikey++) {
              itsgotMSK(ikey) = false;
            }
          }
          itsgotMSK(iMSK - 1) = true;
          //
          // String values shorter than 8 characters are
          // padded with blanks. Remove those.
          //
          std::string val = kw->asString();
          RTrimInPlace(val, ' ');
          if (kwname.substr(3, 1) == "C") {
            itsMSKC(iMSK - 1) = val;
          } else if (kwname.substr(3, 1) == "N") {
            itsMSKN(iMSK - 1) = val;
          } else if (kwname.substr(3, 1) == "V") {
            itsMSKV(iMSK - 1) = val;
          } else {
            *itsLog << LogIO::WARN << "MSBinaryTable found unknown MSK keyword: " << kwname
                    << ". It will be ignored" << LogIO::POST;
          }
        } else {
          *itsLog << LogIO::WARN << "MSBinaryTable found unknown MSK keyword: " << kwname
                  << ". It will be ignored" << LogIO::POST;
        }
      } else {
        // Add a keyword of the proper type to the keyword
        // list.
        //
        switch (kw->type()) {
          case FITS::NOVALUE:
            itsKwSet.define(kwname, "");
            // NOVALUE fields become string keywords with an emtpy string.
            *itsLog << LogIO::NORMAL << "FITS::NOVALUE found" << LogIO::POST;
            break;
          case FITS::LOGICAL:
            itsKwSet.define(kwname, kw->asBool());
            break;
          case FITS::CHAR:
            itsKwSet.define(kwname, kw->asString());
            break;
          case FITS::STRING:
            itsKwSet.define(kwname, kw->asString());
            break;
          case FITS::LONG:
            itsKwSet.define(kwname, kw->asInt());
            break;
          case FITS::FLOAT:
            itsKwSet.define(kwname, kw->asFloat());
            break;
          case FITS::DOUBLE:
            itsKwSet.define(kwname, kw->asDouble());
            break;
          case FITS::COMPLEX:
            itsKwSet.define(kwname, kw->asComplex());
            break;
          default:
            *itsLog << LogIO::WARN << "Internal error: unrecognized table data type for keyword "
                    << kwname << " type = " << kw->type() << LogIO::POST;
            continue;
        }

        //
        // Add any comment in.
        //
        itsKwSet.setComment(kwname, kw->comm());
      }

    } else {
      //
      // Reserved keywords are handled elsewhere.
      //
    }  // end of if(!kw->isreserved())
  }  // end of loop over kw list

  //
  // Handle the version keyword; make it a table keyword. The
  // VERSION should be defined in a proper MSFITS file (written by
  // ms2fits), but if it is not, the version will get the value
  // FITS::minInt.
  //
  itsKwSet.define("VERSION", extver());
}

//
// Convert FITS field descriptions to TableColumn descriptions. Also
// take into account the storage options specified in the MSK's.
//
void FITSIDItoMS1::describeColumns() {
  int defaultOption = ColumnDesc::FixedShape;
  int option = defaultOption;
  //
  // Loop over the fields in the FITS table.
  //
  int nfield = tfields();  // nr of fields in the FITS table

  ConstFitsKeywordList& kwl = kwlist();

  //
  // Get shape vector from MAXISn fields for UV_DATA extensions
  // and determine if there are WEIGHTS in the UV data
  //
  std::string extname(FITSIDItoMS1::extname());
  RTrimInPlace(extname, ' ');

  Vector<int> maxis(0);
  if (extname == "UV_DATA") {
    const FitsKeyword* kw;
    std::string kwname;
    kwl.first();
    unsigned int ctr = 0;

    weightypKwPresent_p = false;
    weightyp_p = "";
    if (itsCorrelat == "DIFX" || itsCorrelat == "VLBA") weightyp_p = "CORRELAT";
    nStokes_p = 1;
    nBand_p = 1;
    visScl_p = 1.0;

    while ((kw = kwl.next())) {
      kwname = kw->name();
      if (kwname.substr(0, 5) == "MAXIS") {
        maxis.resize(++ctr, true);
        maxis(ctr - 1) = kw->asInt();
        //		cout << "**maxis=" << maxis << endl;
      } else if (kwname.substr(0, 7) == "NO_STKD") {
        nStokes_p = kw->asInt();
        //		cout << "**nStokes=" << nStokes_p << endl;
      } else if (kwname.substr(0, 7) == "NO_BAND") {
        nBand_p = kw->asInt();
        //		cout << "**nBand=" << nBand_p << endl;
      } else if (kwname.substr(0, 8) == "WEIGHTYP") {
        weightypKwPresent_p = true;
        weightyp_p = kw->asString();
        ToUpperCaseInPlace(weightyp_p);
        TrimInPlace(weightyp_p);
        if (weightyp_p != "NORMAL" && weightyp_p != "CORRELAT") {
          *itsLog << LogIO::WARN << "Found WEIGHTYP keyword with value \"" << weightyp_p
                  << "\" in UV_DATA table. Presently this keyword is ignored." << LogIO::POST;
        }
      } else if (kwname.substr(0, 8) == "VIS_SCAL") {
        visScl_p = kw->asDouble();
      }
    }

    if (maxis.nelements() > 1) {
      if (maxis(1) == 2) {
        uv_data_hasWeights_p = false;
      } else if (maxis(1) == 3) {
        uv_data_hasWeights_p = true;
      } else {
        uv_data_hasWeights_p = false;
        *itsLog << LogIO::WARN << "Invalid value for MAXIS1 keyword in UV_DATA table " << maxis(1)
                << " should be 2 or 3. Will try to continue ..." << LogIO::POST;
      }
    } else {
      uv_data_hasWeights_p = false;
      *itsLog << LogIO::WARN
              << "Could not find MAXIS1 keyword in UV_DATA table. FITS IDI file probably invalid."
              << LogIO::POST;
    }
  }

  for (int icol = 0; icol < nfield; icol++) {
    itsNelem(icol) = field(icol).nelements();

    //
    // Get the name of the field. (Names shorter than 8 characters
    // are padded with blanks. Remove those.)
    //
    std::string colname(ttype(icol));
    RTrimInPlace(colname, ' ');
    ///	cout << "Doing field " << icol << " with name " << colname << endl;

    // cout << "colname=" << colname << endl;

    if (extname == "UV_DATA" && colname == "FLUX") {
      colname = "DATA";
    }

    if (extname == "WEATHER" && colname == "WVR_H2O") weather_hasWater_p = true;
    if (extname == "WEATHER" && colname == "IONOS_ELECTRON") weather_hasElectron_p = true;

    //
    // Check if the name exists.
    //
    if (itsTableDesc.isColumn(colname)) {
      //
      // Yes, as a column name.  Append the column number to
      // this name.
      //
      ostringstream newname;
      newname << colname << "." << icol;
      colname = newname.str();
      //
      // Issue a warning.
      //
      *itsLog << LogIO::WARN << "Duplicate column name : " << ttype(icol)
              << " this occurance will be named " << colname << LogIO::POST;

    } else if (itsTableDesc.keywordSet().isDefined(colname)) {
      //
      // Yes, as a keyword name.  Rename the offending keyword;
      // the column name takes precedence!
      //
      std::string newname = colname + "-keyword";
      ///	    cout << "Duplicate name (keyword&  column) : " << ttype(icol)
      ///		 << " keyword will be renamed " << newname << endl;
      itsTableDesc.rwKeywordSet().renameField(newname, colname);
    }

    //
    // Get a shorthand Bool for array versus scalar.
    //
    bool isSHAPEd = false;
    std::string SHAPEstr = "()";
    //	cout << colname << " is";
    if (field(icol).fieldtype() == FITS::CHAR || field(icol).fieldtype() == FITS::STRING) {
      //	    cout << " a String-type column";
      //
      // See whether MSK SHAPE is defined. If so: array.
      //
      for (unsigned int ikey = 0; ikey < itsNrMSKs; ikey++) {
        if (itsgotMSK(ikey) && (itsMSKC(ikey) == colname)) {
          if (itsMSKN(ikey) == "SHAPE") {
            isSHAPEd = true;
            SHAPEstr = itsMSKV(ikey);
            itsIsArray(icol) = true;
            cout << " (Array)";
            itsgotMSK(ikey) = false;
          }
        }
      }

    } else if (itsNelem(icol) > 1) {
      // multi-element vector or other array
      itsIsArray(icol) = true;
      //	    cout << " a multi-element non-String-type Array column";

    } else {
      //	    cout << " a non-String-type column";
      //
      // See whether MSK SHAPE is defined. If so: array.
      //
      for (unsigned int ikey = 0; ikey < itsNrMSKs; ikey++) {
        if (itsgotMSK(ikey) && (itsMSKC(ikey) == colname)) {
          if (itsMSKN(ikey) == "SHAPE") {
            SHAPEstr = itsMSKV(ikey);
            itsIsArray(icol) = true;
            isSHAPEd = true;
            //			cout << " (0/1 element Vector)";
            itsgotMSK(ikey) = false;
          }
        }
      }
    }
    //	cout << endl;

    //
    // Get the shape vector for arrays.
    //
    int ndim = 1;
    IPosition shape(ndim);

    if (itsIsArray(icol)) {
      //
      // Array-type columns must get a shape defined. For
      // matrices and higher-dimension arrays the shape is read
      // from the FITS keyword TDIM, but for vectors it must be
      // derived from the repeat count in the FITS keyword TFORM.
      //

      if (extname == "UV_DATA" && colname == "DATA") {
        shape.resize(maxis(0));
        for (int id = 0; id < maxis(0); id++) {
          shape(id) = maxis(id + 1);
        }
        //		cout << "   shape = " << shape << endl;
      }

      else {
        std::string dimstr(tdim(icol));
        std::string formstr(tform(icol));
        if (dimstr.substr(0, 1) == "(") {
          //
          // TDIM key given as a string (dim1,dim2,...). Decode
          // the substring inside the parentheses. Again,
          // strings shorter than 8 characters were padded with
          // blanks; remove those.
          //
          RTrimInPlace(dimstr, ' ');
          dimstr = dimstr.substr(1, dimstr.length() - 2);
          Vector<std::string> dimvec(stringToVector(dimstr));
          ndim = dimvec.nelements();
          shape.resize(ndim);
          for (int id = 0; id < ndim; id++) {
            shape(id) = atoi(dimvec(id).c_str());
          }
          //		cout << "   shape = " << shape << endl;

        } else if (isSHAPEd) {
          //
          // Vector of strings or degenerated vector.  Use the
          // substring inside the parentheses as shape.
          //
          dimstr = SHAPEstr.size() < 2 ? "" : SHAPEstr.substr(1, SHAPEstr.length() - 2);
          shape(0) = atoi(dimstr.c_str());
          //		cout << "   shape = " << shape << endl;

        } else {
          //
          // This must be a normal Vector. Derive its length
          // from the repeat count in the FITS key TFORM. Again,
          // strings shorter than 8 characters were padded with
          // blanks; remove those.
          //
          RTrimInPlace(formstr, ' ');
          formstr = formstr.substr(0, formstr.length() - 1);
          shape(0) = atoi(formstr.c_str());
          //		cout << "    shape = " << shape << endl;
        }
      }

      //
      // Set the option for the column description. Use the
      // value of MSK OPTIONS if that is defined for this
      // column. Otherwise set the default option.
      //
      option = defaultOption;
      for (unsigned int ikey = 0; ikey < itsNrMSKs; ikey++) {
        if (itsgotMSK(ikey) && (itsMSKC(ikey) == colname)) {
          if (itsMSKN(ikey) == "OPTIONS") {
            if (itsMSKV(ikey) == "DIRECT") {
              option = ColumnDesc::Direct;
              *itsLog << LogIO::DEBUG1 << "found MSK OPTIONS = DIRECT for " << colname
                      << LogIO::POST;
            } else {
              *itsLog << LogIO::WARN << "Invalid MSK OPTIONS = " << itsMSKV(ikey) << " is ignored."
                      << LogIO::POST;
            }
            itsgotMSK(ikey) = false;
          }
        }
      }

    } else {
      ///	    cout << colname << " is a scalar" << endl;
    }

    //
    // Add a column to the table descriptor.
    //

    //
    // Switch on the type of column.
    //
    switch (field(icol).fieldtype()) {
      case FITS::BIT:
        // BIT stored as LOGICAL.

      case FITS::LOGICAL:
        if (itsIsArray(icol)) {
          itsTableDesc.addColumn(ArrayColumnDesc<bool>(colname, "", shape, option));
        } else {
          itsTableDesc.addColumn(ScalarColumnDesc<bool>(colname, ""));
        }
        break;

      case FITS::BYTE:
        // BYTE stored as uChar.
        if (itsIsArray(icol)) {
          itsTableDesc.addColumn(ArrayColumnDesc<unsigned char>(colname, "", shape, option));
        } else {
          itsTableDesc.addColumn(ScalarColumnDesc<unsigned char>(colname, ""));
        }
        break;

      case FITS::SHORT:
        if (itsIsArray(icol)) {
          itsTableDesc.addColumn(ArrayColumnDesc<short>(colname, "", shape, option));
        } else {
          itsTableDesc.addColumn(ScalarColumnDesc<short>(colname, ""));
        }
        break;

      case FITS::LONG:
        if (itsIsArray(icol)) {
          itsTableDesc.addColumn(ArrayColumnDesc<int>(colname, "", shape, option));
        } else {
          itsTableDesc.addColumn(ScalarColumnDesc<int>(colname, ""));
        }
        break;

      case FITS::CHAR:
      case FITS::STRING:
        // was: A CHAR and STRING type is always a string, never an array.
        if (itsIsArray(icol)) {
          itsTableDesc.addColumn(ArrayColumnDesc<std::string>(colname, "", shape, option));
        } else {
          itsTableDesc.addColumn(ScalarColumnDesc<std::string>(colname, ""));
        }
        break;

      case FITS::FLOAT:
        if (itsIsArray(icol)) {
          itsTableDesc.addColumn(ArrayColumnDesc<float>(colname, "", shape, option));
        } else {
          itsTableDesc.addColumn(ScalarColumnDesc<float>(colname, ""));
        }
        break;

      case FITS::DOUBLE:
        if (itsIsArray(icol)) {
          itsTableDesc.addColumn(ArrayColumnDesc<double>(colname, "", shape, option));
        } else {
          itsTableDesc.addColumn(ScalarColumnDesc<double>(colname, ""));
        }
        break;

      case FITS::COMPLEX:
        if (itsIsArray(icol)) {
          itsTableDesc.addColumn(ArrayColumnDesc<Complex>(colname, "", shape, option));
        } else {
          itsTableDesc.addColumn(ScalarColumnDesc<Complex>(colname, ""));
        }
        break;

      case FITS::ICOMPLEX:
        // ICOMPLEX is promoted to DCOMPLEX so no precision is lost.

      case FITS::DCOMPLEX:
        if (itsIsArray(icol)) {
          itsTableDesc.addColumn(ArrayColumnDesc<DComplex>(colname, "", shape, option));
        } else {
          itsTableDesc.addColumn(ScalarColumnDesc<DComplex>(colname, ""));
        }
        break;

      default:
        // VADESC or NOVALUE should not happen in a table.
        *itsLog << LogIO::WARN << "Internal error: column " << icol << " has untranslatable type "
                << field(icol).fieldtype() << LogIO::POST;
        continue;
    }  // end of switch on FITS type

    //
    // Set the comment string if appropriate.  (I don't really
    // understand, why it must be icol+1, but only that way the
    // comments are associated with the proper column names.)
    //
    if (kwl(FITS::TTYPE, icol + 1)) {
      ///	    cout << "icol    = " << icol << endl;
      ///	    cout << "colname = " << colname << endl;
      ///	    cout << "comment = " << kwl(FITS::TTYPE,icol+1)->comm() << endl;
      itsTableDesc.rwColumnDesc(colname).comment() = kwl(FITS::TTYPE, icol + 1)->comm();
    }

    //
    // Attach associated information.
    //
    // Units. Again, strings shorter than 8 characters were padded
    // with blanks; remove those.
    //
    std::string unitstr(tunit(icol));
    RTrimInPlace(unitstr, ' ');
    itsTableDesc.rwColumnDesc(colname).rwKeywordSet().define("UNIT", unitstr);

  }  //		end of loop over columns

  /*
      //
      // For a MeasurementSet main table we will work with tiled storage
      // managers. Define the hypercolumns needed.
      //


      //String extname(FITSIDItoMS1::extname());
      if (extname == "UV_DATA") {
          //
          // Define the tiled hypercube for the data and flag columns.
          //
          itsTableDesc.defineHypercolumn(
              "TiledData",7,
              //stringToVector(MS::columnName(MS::DATA)+","+
              //		   MS::columnName(MS::FLAG)));

              stringToVector(MS::columnName(MS::DATA)));


          //
          // Define the tiled hypercube for the UVW column.
          //
          itsTableDesc.defineHypercolumn(
              "TiledUVW",2,
              stringToVector(MS::columnName(MS::UVW)));

      }
  */
}

//
// Convert the MS-specific keywords in the FITS binary table extension
// header to a TableRecord (itsKwSet).
//
void FITSIDItoMS1::convertMSKeywords() {
  for (unsigned int ikey = 0; ikey < itsNrMSKs; ikey++) {
    if (itsgotMSK(ikey)) {
      if (itsMSKC(ikey) == " ") {
        //
        // Convert to a table keyword.
        //
        ///		cout << "defining table keyword " << itsMSKN(ikey) << endl;
        itsKwSet.define(itsMSKN(ikey), itsMSKV(ikey));
      } else {
        //
        // Convert to a column keyword.
        //
        ///		cout << "defining column keyword " << itsMSKC(ikey)
        ///		     << "." << itsMSKN(ikey) << endl;
        itsTableDesc.rwColumnDesc(itsMSKC(ikey))
            .rwKeywordSet()
            .define(itsMSKN(ikey), itsMSKV(ikey));
      }
    }
  }
}

void FITSIDItoMS1::getAxisInfo() {
  *itsLog << LogOrigin("FitsIDItoMS", "getAxisInfo");
  // Extracts the axis related info. from the MAXISn fields and
  // returns them in the form of arrays.

  ConstFitsKeywordList& kwl = kwlist();

  //
  // Get shape vector from MAXISn fields for UV_DATA extensions
  // Also, get associated CTYPEn CRPIXn CRVALn CDELTn values
  //
  std::string extname(FITSIDItoMS1::extname());
  RTrimInPlace(extname, ' ');
  Vector<int> maxis(0);

  if (extname == "UV_DATA") {
    int nAxis = 0;
    unsigned int imaxis = 0;
    unsigned int idx = 0;
    //    bool setMAXIS = false;
    const FitsKeyword* kw;
    std::string kwname;
    kwl.first();

    // while((kw = kwl.next())&& setMAXIS == false)
    while ((kw = kwl.next())) {
      kwname = kw->name();
      // cout << "kwname1=" << kwname <<endl;
      // cout << "kwname.length=" << kwname.length() <<endl;
      // cout << "idx=" << idx <<endl;
      if (kwname == "MAXIS") {
        nAxis = kw->asInt();
        // cout << "nAxis=" << nAxis << endl;;
        //	setMAXIS = true;
      }
    }
    if (nAxis < 1) {
      throw(AipsError("UV_DATA has no axes!"));
    }
    nPixel_p.resize(nAxis);
    refVal_p.resize(nAxis);
    refPix_p.resize(nAxis);
    delta_p.resize(nAxis);
    coordType_p.resize(nAxis);

    kwl.first();
    while ((kw = kwl.next())) {
      kwname = kw->name();
      idx = kw->index() - 1;
      // cout << "kwname=" << kwname <<endl;
      //  Note: MAXISn are non-reserved FITS keywords
      //  so 'n' does NOT recongnized as index.
      if (kwname.substr(0, 5) == "MAXIS" && kwname.length() > 5) {
        nPixel_p(imaxis++) = kw->asInt();
      }
      if (kwname.substr(0, 5) == "CTYPE") {
        coordType_p(idx) = kw->asString();
        RTrimInPlace(coordType_p(idx), ' ');
      } else if (kwname.substr(0, 5) == "CDELT") {
        delta_p(idx) = kw->asDouble();
      } else if (kwname.substr(0, 5) == "CRPIX") {
        refPix_p(idx) = kw->asDouble();
      } else if (kwname.substr(0, 5) == "CRVAL") {
        refVal_p(idx) = kw->asDouble();
      } else {
      }
    }

    /**
      for(int ctr=0;ctr<nAxis;ctr++)
        {
          //coordType_p(ctr) = priGroup_p.ctype(ctr);
          //refVal_p(ctr) = static_cast<double>(priGroup_p.crval(ctr));
          //refPix_p(ctr) = static_cast<double>(priGroup_p.crpix(ctr));
          //delta_p(ctr) = static_cast<double>(priGroup_p.cdelt(ctr));
          coordType_p(ctr) = ctype(ctr);
          refVal_p(ctr) = static_cast<double>(crval(ctr));
          refPix_p(ctr) = static_cast<double>(crpix(ctr));
          delta_p(ctr) = static_cast<double>(cdelt(ctr));
        }
      **/

    //    cout << "nPixel_p=" << nPixel_p << endl;
    //    cout << "coordType_p=" << coordType_p << endl;
    //    cout << "refVal_p=" << refVal_p << endl;
    //    cout << "refPix_p=" << refPix_p << endl;
    //    cout << "delta_p=" << delta_p << endl;
  }

  // Check if required axes are there
  if (getIndex(coordType_p, "COMPLEX") < 0) {
    *itsLog << "Data does not have a COMPLEX axis" << LogIO::EXCEPTION;
  }
  if (getIndex(coordType_p, "STOKES") < 0) {
    *itsLog << "Data does not have a STOKES axis" << LogIO::EXCEPTION;
  }
  if (getIndex(coordType_p, "FREQ") < 0) {
    *itsLog << "Data does not have a FREQ axis" << LogIO::EXCEPTION;
  }
  if ((getIndex(coordType_p, "RA") < 0) && (getIndex(coordType_p, "RA---SIN") < 0) &&
      (getIndex(coordType_p, "RA---NCP") < 0) && (getIndex(coordType_p, "RA---SCP") < 0)) {
    *itsLog << "Data does not have a RA axis" << LogIO::EXCEPTION;
  }
  if ((getIndex(coordType_p, "DEC") < 0) && (getIndex(coordType_p, "DEC--SIN") < 0) &&
      (getIndex(coordType_p, "DEC--NCP") < 0) && (getIndex(coordType_p, "DEC--SCP") < 0)) {
    *itsLog << "Data does not have a DEC axis" << LogIO::EXCEPTION;
  }

  // Sort out the order of the polarizations and find the sort indices
  // to put them in 'standard' order: PP,PQ,QP,QQ
  const unsigned int iPol = getIndex(coordType_p, "STOKES");
  const unsigned int numCorr = nPixel_p(iPol);
  corrType_p.resize(numCorr);
  for (unsigned int i = 0; i < numCorr; i++) {
    // note: 1-based ref pix
    corrType_p(i) = ifloor(refVal_p(iPol) + (i + 1 - refPix_p(iPol)) * delta_p(iPol) + 0.5);
    // convert AIPS-convention Stokes description to Casacore enum
    //    cout << "corrType_p="<< corrType_p(i) <<endl;
    switch (corrType_p(i)) {
      case -8:
        corrType_p(i) = Stokes::YX;
        break;
      case -7:
        corrType_p(i) = Stokes::XY;
        break;
      case -6:
        corrType_p(i) = Stokes::YY;
        break;
      case -5:
        corrType_p(i) = Stokes::XX;
        break;
      case -4:
        corrType_p(i) = Stokes::LR;
        break;
      case -3:
        corrType_p(i) = Stokes::RL;
        break;
      case -2:
        corrType_p(i) = Stokes::LL;
        break;
      case -1:
        corrType_p(i) = Stokes::RR;
        break;
      case 1:
        corrType_p(i) = Stokes::XX;
        break;  // not correct but for a quick fix for sma data
        // corrType_p(i) = Stokes::I; break;
      case 2:
        corrType_p(i) = Stokes::Q;
        break;
      case 3:
        corrType_p(i) = Stokes::U;
        break;
      case 4:
        corrType_p(i) = Stokes::V;
        break;

      default:
        if (corrType_p(i) < -8 || corrType_p(i) > 4) {
          *itsLog << "Unknown Correlation type: " << corrType_p(i) << LogIO::EXCEPTION;
        }
    }
  }

  Vector<int> tmp(corrType_p.copy());
  // Sort the polarizations to standard order. Could probably use
  // GenSortIndirect here.
  GenSort<int>::sort(corrType_p);
  corrIndex_p.resize(numCorr);
  // Get the sort indices to rearrange the data to standard order
  for (unsigned int i = 0; i < numCorr; i++) {
    for (unsigned int j = 0; j < numCorr; j++) {
      if (corrType_p(j) == tmp(i)) corrIndex_p[i] = j;
    }
  }
  // Get the sort indexes to rearrange the data in swapped
  // cross-polarization order
  corrSwapIndex_p.resize(numCorr);
  for (unsigned int i = 0; i < numCorr; i++) {
    int tmpType = tmp(i);
    switch (tmpType) {
      case Stokes::XY:
        tmpType = Stokes::YX;
        break;
      case Stokes::YX:
        tmpType = Stokes::XY;
        break;
      case Stokes::RL:
        tmpType = Stokes::LR;
        break;
      case Stokes::LR:
        tmpType = Stokes::RL;
        break;
    }
    for (unsigned int j = 0; j < numCorr; j++) {
      if (corrType_p(j) == tmpType) corrSwapIndex_p[i] = j;
    }
  }

  // Figure out the correlation products from the polarizations
  corrProduct_p.resize(2, numCorr);
  corrProduct_p = 0;
  for (unsigned int i = 0; i < numCorr; i++) {
    const Stokes::StokesTypes cType = Stokes::type(corrType_p(i));
    std::optional<int> receptor = Stokes::receptor1(cType);
    if (receptor.has_value()) {
      corrProduct_p(0, i) = *receptor;
      //      cout << "corrProcut_p(0,"<< i <<")=" << corrProduct_p(0,i);
    } else {
      *itsLog << "Cannot deduce receptor 1 for correlations of type: " << Stokes::name(cType)
              << LogIO::EXCEPTION;
    }
    receptor = Stokes::receptor2(cType);
    if (receptor.has_value()) {
      corrProduct_p(1, i) = *receptor;
      //      cout << "corrProcut_p(1,"<< i <<")=" << corrProduct_p(1,i);
    } else {
      *itsLog << "Cannot deduce receptor 2 for correlations of type: " << Stokes::name(cType)
              << LogIO::EXCEPTION;
    }
  }

  // Save the object name, we may need it (for single source fits)
  const FitsKeyword* kwp;
  object_p = (kwp = kw(FITS::OBJECT)) ? kwp->asString() : "unknown";
  RTrimInPlace(object_p, ' ');
  // Save the array name
  if (array_p == "" || array_p == "unknown") {
    array_p = (kwp = kw(FITS::TELESCOP)) ? kwp->asString() : "unknown";
    RTrimInPlace(array_p, ' ');
  }
  if (array_p == "" || array_p == "unknown") {
    array_p = (kwp = kw("ARRNAM")) ? kwp->asString() : "unknown";
    RTrimInPlace(array_p, ' ');
  }

  // Save the RA/DEC epoch (for ss fits)
  epoch_p = (kwp = kw(FITS::EPOCH)) ? kwp->asFloat() : 2000.0;

  // Get the spectral information
  freqsys_p = MFrequency::TOPO;
  restfreq_p = 0.0;
  Record header;
  Vector<std::string> ignore;
  bool ok = FITSKeywordUtil::getKeywords(header, kwlist(), ignore);
  if (ok) {
    int spectralAxis;
    double referenceChannel, referenceFrequency, deltaFrequency;
    Vector<double> frequencies;
    MDoppler::Types velPref;
    // Many of the following aren't used since they have been obtained
    // in other ways.
    ok = FITSSpectralUtil::fromFITSHeader(spectralAxis, referenceChannel, referenceFrequency,
                                          deltaFrequency, frequencies, freqsys_p, velPref,
                                          restfreq_p, *itsLog, header);
  }
}

void FITSIDItoMS1::setupMeasurementSet(const std::string& MSFileName, bool useTSM, bool mainTbl,
                                       bool addCorrMod, bool addSyscal, bool addWeather,
                                       bool addGainCurve, bool addPhaseCal, bool addEOP) {
  int nCorr = 0;
  int nChan = 0;
  int nIF_p = 0;

  std::string telescop;

  if (mainTbl) {
    nCorr = nPixel_p(getIndex(coordType_p, "STOKES"));
    nChan = nPixel_p(getIndex(coordType_p, "FREQ"));
    nIF_p = getIndex(coordType_p, "BAND");
    if (nIF_p >= 0) {
      nIF_p = nPixel_p(nIF_p);
    } else {
      nIF_p = 1;
    }
    // determine telescop here
  }
  // cout << "===> nIF_p=" << nIF_p <<endl;
  //  Make the MS table
  TableDesc td = MS::requiredTableDesc();

  // Even though we know the data is going to be the same shape throughout I'll
  // still create a column that has a variable shape as this will permit MS's
  // with other shapes to be appended.
  MS::addColumnToDesc(td, MS::DATA, 2);
  Vector<std::string> tiledDataNames;
  std::string hcolName = "TiledDATA";
  td.defineHypercolumn(hcolName, 3, stringToVector("DATA"));
  tiledDataNames.resize(1);
  tiledDataNames[0] = hcolName;

  // Add this optional column (random group fits can have a
  // weight per visibility) if the FITS IDI data actually contains it
  if (uv_data_hasWeights_p) {
    MS::addColumnToDesc(td, MS::WEIGHT_SPECTRUM, 2);
    MS::addColumnToDesc(td, MS::SIGMA_SPECTRUM, 2);
  }

  if (mainTbl && useTSM) {
    td.defineHypercolumn("TiledDATA", 3, stringToVector(MS::columnName(MS::DATA)));
    td.defineHypercolumn("TiledFlag", 3, stringToVector(MS::columnName(MS::FLAG)));
    td.defineHypercolumn("TiledFlagCategory", 4, stringToVector(MS::columnName(MS::FLAG_CATEGORY)));
    if (uv_data_hasWeights_p) {
      td.defineHypercolumn("TiledWgtSpectrum", 3,
                           stringToVector(MS::columnName(MS::WEIGHT_SPECTRUM)));
    }
    td.defineHypercolumn("TiledUVW", 2, stringToVector(MS::columnName(MS::UVW)));
    td.defineHypercolumn("TiledWgt", 2, stringToVector(MS::columnName(MS::WEIGHT)));
    td.defineHypercolumn("TiledSigma", 2, stringToVector(MS::columnName(MS::SIGMA)));
  }
  SetupNewTable newtab(MSFileName, td, Table::New);

  // Set the default Storage Manager to be the Incr one
  unsigned int cache_val = 32768;
  IncrementalStMan incrStMan("ISMData", cache_val);
  newtab.bindAll(incrStMan, true);

  // Choose an appropriate tileshape
  IPosition dataShape(2, nCorr, nChan);
  IPosition tshape = MSTileLayout::tileShape(dataShape, itsObsType, telescop);

  if (tshape.nelements() != 3) {
    throw(AipsError("TileShape has to have 3 elememts "));
  }

  IPosition tileShape(tshape);

  if (mainTbl) {
    IncrementalStMan incrStMan0("Array_ID", cache_val);
    newtab.bindColumn(MS::columnName(MS::ARRAY_ID), incrStMan0);
    IncrementalStMan incrStMan1("EXPOSURE", cache_val);
    newtab.bindColumn(MS::columnName(MS::EXPOSURE), incrStMan1);
    IncrementalStMan incrStMan2("FEED1", cache_val);
    newtab.bindColumn(MS::columnName(MS::FEED1), incrStMan2);
    IncrementalStMan incrStMan3("FEED2", cache_val);
    newtab.bindColumn(MS::columnName(MS::FEED2), incrStMan3);
    IncrementalStMan incrStMan4("FIELD_ID", cache_val);
    newtab.bindColumn(MS::columnName(MS::FIELD_ID), incrStMan4);
    IncrementalStMan incrStMan6("INTERVAL", cache_val);
    newtab.bindColumn(MS::columnName(MS::INTERVAL), incrStMan6);
    IncrementalStMan incrStMan7("OBSERVATION_ID", cache_val);
    newtab.bindColumn(MS::columnName(MS::OBSERVATION_ID), incrStMan7);
    IncrementalStMan incrStMan8("PROCESSOR_ID", cache_val);
    newtab.bindColumn(MS::columnName(MS::PROCESSOR_ID), incrStMan8);
    IncrementalStMan incrStMan9("SCAN_NUMBER", cache_val);
    newtab.bindColumn(MS::columnName(MS::SCAN_NUMBER), incrStMan9);
    IncrementalStMan incrStMan10("STATE_ID", cache_val);
    newtab.bindColumn(MS::columnName(MS::STATE_ID), incrStMan10);
    IncrementalStMan incrStMan11("TIME", cache_val);
    newtab.bindColumn(MS::columnName(MS::TIME), incrStMan11);
    IncrementalStMan incrStMan12("TIME_CENTROID", cache_val);
    newtab.bindColumn(MS::columnName(MS::TIME_CENTROID), incrStMan12);

    // Bind FLAG_ROW, ANTENNA1, ANTENNA2 and DATA_DESC_ID to the standardStMan
    // as they may change sufficiently frequently to make the
    // incremental storage manager inefficient for these columns.

    StandardStMan aipsStMan0("ANTENNA1", cache_val);
    newtab.bindColumn(MS::columnName(MS::ANTENNA1), aipsStMan0);
    StandardStMan aipsStMan1("ANTENNA2", cache_val);
    newtab.bindColumn(MS::columnName(MS::ANTENNA2), aipsStMan1);
    StandardStMan aipsStMan2("DATA_DESC_ID", cache_val);
    newtab.bindColumn(MS::columnName(MS::DATA_DESC_ID), aipsStMan2);
    StandardStMan aipsStMan3("FLAG_ROW", cache_val / 4);
    newtab.bindColumn(MS::columnName(MS::FLAG_ROW), aipsStMan3);

    TiledShapeStMan tiledStMan1f("TiledFlag", tileShape);
    TiledShapeStMan tiledStMan1fc("TiledFlagCategory",
                                  IPosition(4, tileShape(0), tileShape(1), 1, tileShape(2)));
    TiledShapeStMan tiledStMan2("TiledWgtSpectrum", tileShape);
    TiledColumnStMan tiledStMan3("TiledUVW", IPosition(2, 3, 1024));
    TiledShapeStMan tiledStMan4("TiledWgt", IPosition(2, tileShape(0), tileShape(2)));
    TiledShapeStMan tiledStMan5("TiledSigma", IPosition(2, tileShape(0), tileShape(2)));

    // Bind the DATA, FLAG & WEIGHT_SPECTRUM columns to the tiled stman

    TiledShapeStMan tiledStMan1Data("TiledDATA", tileShape);

    newtab.bindColumn(MS::columnName(MS::DATA), tiledStMan1Data);

    newtab.bindColumn(MS::columnName(MS::FLAG), tiledStMan1f);
    newtab.bindColumn(MS::columnName(MS::FLAG_CATEGORY), tiledStMan1fc);
    if (uv_data_hasWeights_p) {
      newtab.bindColumn(MS::columnName(MS::WEIGHT_SPECTRUM), tiledStMan2);
    }

    newtab.bindColumn(MS::columnName(MS::UVW), tiledStMan3);
    newtab.bindColumn(MS::columnName(MS::WEIGHT), tiledStMan4);
    newtab.bindColumn(MS::columnName(MS::SIGMA), tiledStMan5);
  }
  // avoid lock overheads by locking the table permanently
  TableLock lock(TableLock::AutoLocking);
  MeasurementSet ms(newtab, lock);
  // MeasurementSet ms(newtab);

  // create all subtables
  // we make new tables with 0 rows
  Table::TableOption option = Table::New;
  // Set up the subtables for the UVFITS MS
  ms.createDefaultSubtables(option);

  // Since the MS SOURCE table is presently not filled,
  // its creation is commented out here.
  //   // add the optional Source sub table to allow for
  //   // specification of the rest frequency
  //   TableDesc sourceTD=MSSource::requiredTableDesc();
  //   SetupNewTable sourceSetup(ms.sourceTableName(),sourceTD,option);
  //   ms.rwKeywordSet().defineTable(MS::keywordName(MS::SOURCE),
  //  				 Table(sourceSetup,0));

  if (addCorrMod) {
    cout << "Correlator model table setup needs to be inplemented." << endl;
  }

  if (addSyscal) {
    TableDesc td = MSSysCal::requiredTableDesc();
    MSSysCal::addColumnToDesc(td, MSSysCal::TSYS);
    SetupNewTable tabSetup(ms.sysCalTableName(), td, option);
    ms.rwKeywordSet().defineTable(MS::keywordName(MS::SYSCAL), Table(tabSetup));
  }

  if (addWeather) {
    TableDesc td = MSWeather::requiredTableDesc();
    MSWeather::addColumnToDesc(td, MSWeather::DEW_POINT);
    if (weather_hasWater_p) MSWeather::addColumnToDesc(td, MSWeather::H2O);
    if (weather_hasElectron_p) MSWeather::addColumnToDesc(td, MSWeather::IONOS_ELECTRON);
    MSWeather::addColumnToDesc(td, MSWeather::PRESSURE);
    MSWeather::addColumnToDesc(td, MSWeather::TEMPERATURE);
    MSWeather::addColumnToDesc(td, MSWeather::WIND_DIRECTION);
    MSWeather::addColumnToDesc(td, MSWeather::WIND_SPEED);
    SetupNewTable tabSetup(ms.weatherTableName(), td, option);
    ms.rwKeywordSet().defineTable(MS::keywordName(MS::WEATHER), Table(tabSetup));
  }

  if (addGainCurve) {
    TableDesc td;
    std::string name = "GAIN_CURVE";

    td.comment() = "Gain curve table";
    td.addColumn(ScalarColumnDesc<int>("ANTENNA_ID", "Antenna identifier"));
    td.addColumn(ScalarColumnDesc<int>("FEED_ID", "Feed identifier"));
    td.addColumn(ScalarColumnDesc<int>("SPECTRAL_WINDOW_ID", "Spectral window identifier"));
    td.addColumn(ScalarColumnDesc<double>(
        "TIME", "Midpoint of time for which this set of parameters is accurate"));
    td.addColumn(ScalarColumnDesc<double>("INTERVAL",
                                          "Interval for which this set of parameters is accurate"));
    td.addColumn(ScalarColumnDesc<std::string>("TYPE", "Gain curve type"));
    td.addColumn(ScalarColumnDesc<int>("NUM_POLY", "Number of terms in polynomial"));
    td.addColumn(ArrayColumnDesc<float>("GAIN", "Gain polynomial"));
    td.addColumn(ArrayColumnDesc<float>("SENSITIVITY", "Antenna sensitivity"));
    TableMeasValueDesc measVal(td, "TIME");
    TableMeasDesc<MEpoch> measCol(measVal);
    measCol.write(td);
    TableQuantumDesc timeTqd(td, "TIME", Unit("s"));
    timeTqd.write(td);
    TableQuantumDesc intervalTqd(td, "INTERVAL", Unit("s"));
    intervalTqd.write(td);
    TableQuantumDesc sensTqd(td, "SENSITIVITY", Unit("K/Jy"));
    sensTqd.write(td);
    SetupNewTable tableSetup(ms.tableName() + "/" + name, td, option);
    ms.rwKeywordSet().defineTable("GAIN_CURVE", Table(tableSetup));
  }

  if (addPhaseCal) {
    TableDesc td;
    std::string name = "PHASE_CAL";

    td.comment() = "Phase calibration table";
    td.addColumn(ScalarColumnDesc<int>("ANTENNA_ID", "Antenna identifier"));
    td.addColumn(ScalarColumnDesc<int>("FEED_ID", "Feed identifier"));
    td.addColumn(ScalarColumnDesc<int>("SPECTRAL_WINDOW_ID", "Spectral window identifier"));
    td.addColumn(ScalarColumnDesc<double>(
        "TIME", "Midpoint of time for which this set of parameters is accurate"));
    td.addColumn(ScalarColumnDesc<double>("INTERVAL",
                                          "Interval for which this set of parameters is accurate"));
    td.addColumn(ScalarColumnDesc<int>("NUM_TONES", "Number of phase-cal tones"));
    td.addColumn(ArrayColumnDesc<double>("TONE_FREQUENCY", "Phase-cal tone frequency"));
    td.addColumn(ArrayColumnDesc<Complex>("PHASE_CAL", "Phase-cal measurement"));
    td.addColumn(ScalarColumnDesc<double>("CABLE_CAL", "Cable calibration measurement"));
    TableMeasValueDesc measVal(td, "TIME");
    TableMeasDesc<MEpoch> measCol(measVal);
    measCol.write(td);
    TableQuantumDesc timeTqd(td, "TIME", Unit("s"));
    timeTqd.write(td);
    TableQuantumDesc intervalTqd(td, "INTERVAL", Unit("s"));
    intervalTqd.write(td);
    TableQuantumDesc toneFreqTqd(td, "TONE_FREQUENCY", Unit("Hz"));
    toneFreqTqd.write(td);
    TableQuantumDesc cableCalTqd(td, "CABLE_CAL", Unit("s"));
    cableCalTqd.write(td);
    SetupNewTable tableSetup(ms.tableName() + "/" + name, td, option);
    ms.rwKeywordSet().defineTable("PHASE_CAL", Table(tableSetup));
  }

  if (addEOP) {
    TableDesc td;
    std::string name = "EARTH_ORIENTATION";

    td.comment() = "Earth orientation parameters table";
    td.addColumn(
        ScalarColumnDesc<double>("TIME", "Time for which this set of parameters is accurate"));
    td.addColumn(ScalarColumnDesc<int>("OBSERVATION_ID", "Observation identifier"));
    td.addColumn(ScalarColumnDesc<double>("UT1_UTC", "UT1-UTC"));
    td.addColumn(ArrayColumnDesc<double>("PM", "Position of celestial pole"));
    td.addColumn(ScalarColumnDesc<std::string>("TYPE", "EOP type"));
    TableMeasValueDesc measVal(td, "TIME");
    TableMeasDesc<MEpoch> measCol(measVal);
    measCol.write(td);
    TableQuantumDesc timeTqd(td, "TIME", Unit("s"));
    timeTqd.write(td);
    TableQuantumDesc ut1utcTqd(td, "UT1_UTC", Unit("s"));
    ut1utcTqd.write(td);
    TableQuantumDesc pmTqd(td, "PM", Unit("rad"));
    pmTqd.write(td);
    SetupNewTable tableSetup(ms.tableName() + "/" + name, td, option);
    ms.rwKeywordSet().defineTable("EARTH_ORIENTATION", Table(tableSetup));
  }

  // update the references to the subtable keywords
  ms.initRefs();

  {  // Set the TableInfo
    TableInfo& info(ms.tableInfo());
    info.setType(TableInfo::type(TableInfo::MEASUREMENTSET));
    info.setSubType(std::string("FITS-IDI"));
    info.readmeAddLine("This is a measurement set Table holding astronomical observations");
  }

  ms_p = ms;
  msc_p = new MSColumns(ms_p);
}

// Van Vleck relationship
static double rho_2(double r) { return sin((M_PI * r) / 2); }

// Fred Schwab's rational approximation for 2-bit sampling with n =
// 3.336 and optimally chosen v_0.  See VLBA Correlator Memo 75.
static double rho_4(double r) {
  double rr = r * r;
  double num, den;

  num = 1.1329552 - 3.1056902 * rr + 2.9296994 * rr * rr - 0.90122460 * rr * rr * rr;
  den = 1 - 2.7056559 * rr + 2.5012473 * rr * rr - 0.73985978 * rr * rr * rr;

  return (num / den) * r;
}

void FITSIDItoMS1::fillMSMainTable(const std::string& MSFileName, int& nField, int& nSpW) {
  // Get access to the MS columns
  // MSColumns& msc(*msc_p);

  MeasurementSet ms(MSFileName, Table::Update);
  MSColumns msc(ms);
  if (!firstMain) {
    ms_p = ms;
    msc_p = new MSColumns(ms_p);
  }

  // get the random group parameter names
  int tFields;  //(nParams)
  int nRows;    //(nGroups)
  int MSnRows;
  MSnRows = msc.nrow();
  Vector<int> scans;
  scans = 0;
  msc.scanNumber().getColumn(scans);
  // cout << msc.scanNumber().getColumn() <<endl;
  // cout << msc.scanNumber(0)<<endl;

  tFields = tfields();
  nRows = nrows();
  // cout << "tFields=" << tFields << endl;
  // cout << "nrows=" << nRows << endl;
  // cout << "msnrows=" << MSnRows << endl;
  // cout << "scanNumber=" << nScan<< endl;

  Vector<std::string> tType(tFields);

  for (int i = 0; i < tFields; i++) {
    tType(i) = ttype(i);
    RTrimInPlace(tType(i), ' ');
  }

  // cout << "tType=" << tType(0) << endl;

  // cout << "STOKES POS=" << getIndex(coordType_p,"STOKES") << endl;
  // cout << "FREQ POS=" << getIndex(coordType_p,"FREQ") << endl;

  int nCorr = nPixel_p(getIndex(coordType_p, "STOKES"));
  int nChan = nPixel_p(getIndex(coordType_p, "FREQ"));
  // cout << "nCorr=" << nCorr << endl;
  // cout << "nChan=" << nChan << endl;

  Matrix<Complex> vis(nCorr, nChan);
  Matrix<float> sigmaSpec(nCorr, nChan);
  Matrix<float> weightSpec(nCorr, nChan);

  std::vector<float> fftIn(nChan + 1), fftOut(nChan + 1);
  FFTW::Plan redftPlan = FFTW::plan_redft00(IPosition(1, nChan + 1), fftIn.data(), fftOut.data());

  const int nCat = 3;  // three initial categories
  // define the categories
  Vector<std::string> cat(nCat);
  cat(0) = "FLAG_CMD";
  cat(1) = "ORIGINAL";
  cat(2) = "USER";
  msc.flagCategory().rwKeywordSet().define("CATEGORY", cat);
  Cube<bool> flagCat(nCorr, nChan, nCat, false);
  Matrix<bool> flag = flagCat.xyPlane(0);  // references flagCat's storage

  // find out the indices for U, V and W, there are several naming schemes
  int iU, iV, iW;
  iU = getIndexContains(tType, "UU");
  iV = getIndexContains(tType, "VV");
  iW = getIndexContains(tType, "WW");
  if (iU < 0 || iV < 0 || iW < 0) {
    throw(AipsError("FitsIDItoMS: Cannot find UVW information"));
  }

  // get index for baseline
  int iBsln = getIndex(tType, "BASELINE");
  // get indices for time
  int iTime0 = getIndex(tType, "DATE");
  int iTime1 = getIndex(tType, "TIME");
  // get index for source
  int iSource = getIndex(tType, "SOURCE_ID");
  if (iSource < 0) iSource = getIndex(tType, "SOURCE");
  // get index for Freq
  int iFreq = getIndex(tType, "FREQID");
  // get index for FLUX
  int iFlux = getIndex(tType, "FLUX");
  // get index for Integration time
  int iInttim = getIndex(tType, "INTTIM");
  // get index for weight
  int iWeight = getIndex(tType, "WEIGHT");

  /*
  cout << "iU=" << iU << endl;
  cout << "iV=" << iV << endl;
  cout << "iW=" << iW << endl;
  cout << "iBsln=" << iBsln << endl;
  cout << "iTime0=" << iTime0 << endl;
  cout << "iTime1=" << iTime1 << endl;
  cout << "iSource=" << iSource << endl;
  cout << "iFreq=" << iFreq << endl;
  cout << "iFlux=" << iFlux << endl;
  */

  receptorAngle_p.resize(1);
  nAnt_p = 0;
  *itsLog << LogIO::NORMAL << "Reading and writing visibility data" << LogIO::POST;

  int row = -1;
  double startTime;
  float interval;
  startTime = 0.0;
  interval = 1;

  ProgressMeter meter(0.0, nRows * 1.0, "FITS-IDI Filler", "Rows copied", "", "", true,
                      nRows / 100);

  Vector<double> uvw(3);  // Move this temporary out of the loop
  Vector<float> _uvw(3);
  int lastSpW;
  lastSpW = -1;
  int putrow = -1;
  //  Double lastTime=0;
  //  bool lastRowFlag=false;
  int nScan = 0;

  if (firstMain) {
    putrow = -1;
  } else {
    putrow = MSnRows - 1;
    nScan = scans(putrow) + 1;
  }
  // cout << "scanNumber=" << nScan<< endl;

  for (int trow = 0; trow < nRows; trow++) {
    // Read next row and
    // get time in MJD seconds
    const double JDofMJD0 = 2400000.5;
    read(1);

    //
    // get actual Time0 data value from field array,
    // then multiply by scale factor and add offset.
    //
    double time;
    memcpy(&time, (static_cast<double*>(data_addr[iTime0])), sizeof(double));
    time *= tscal(iTime0);
    time += tzero(iTime0);
    time -= JDofMJD0;
    // cout << "TIME=" << time << endl;

    if (iTime1 >= 0) {
      double time1;
      memcpy(&time1, (static_cast<double*>(data_addr[iTime1])), sizeof(double));
      time1 *= tscal(iTime1);
      time1 += tzero(iTime1);
      time += time1;
    }
    // cout << "TIME=" << time << endl;

    int _baseline;
    float baseline;
    memcpy(&_baseline, (static_cast<int*>(data_addr[iBsln])), sizeof(int));
    baseline = static_cast<float>(_baseline);
    baseline *= tscal(iBsln);
    baseline += tzero(iBsln);
    // cout << "BASELINE=" << baseline << endl;

    if (field(iU).fieldtype() == FITS::FLOAT) {
      uvw(0) = *static_cast<float*>(data_addr[iU]);
    } else {
      uvw(0) = *static_cast<double*>(data_addr[iU]);
    }
    uvw(0) *= tscal(iU);
    uvw(0) += tzero(iU);
    // cout << "uvw(0)=" << uvw(0) << endl;

    if (field(iV).fieldtype() == FITS::FLOAT) {
      uvw(1) = *static_cast<float*>(data_addr[iV]);
    } else {
      uvw(1) = *static_cast<double*>(data_addr[iV]);
    }
    uvw(1) *= tscal(iV);
    uvw(1) += tzero(iV);
    // cout << "uvw(1)=" << uvw(1) << endl;

    if (field(iW).fieldtype() == FITS::FLOAT) {
      uvw(2) = *static_cast<float*>(data_addr[iW]);
    } else {
      uvw(2) = *static_cast<double*>(data_addr[iW]);
    }
    uvw(2) *= tscal(iW);
    uvw(2) += tzero(iW);
    // cout << "uvw(2)=" << uvw(2) << endl;

    time *= C::day;
    //    cout << "TIME=" << setprecision(11) << time << endl;

    if (row < 0) {
      startTime = time;
      if (firstMain) {
        startTime_p = startTime;
        //	cout << "startTime is set to " << startTime << endl;
      }
    }

    // If integration time is available, use it:
    if (iInttim > -1) {
      memcpy(&interval, (static_cast<float*>(data_addr[iInttim])), sizeof(float));
      interval *= tscal(iInttim);
      // cout << "INTTIM=" << setprecision(11) << interval << endl;
    } else {
      // make a guess at the integration time
      if (row < 0) {
        *itsLog << LogIO::WARN
                << "UV_DATA table contains no integration time information. Will try to derive it "
                   "from TIME."
                << LogIO::POST;
      }
      if (time > startTime) {
        interval = time - startTime;
        msc.interval().fillColumn(interval);
        msc.exposure().fillColumn(interval);
        startTime = DBL_MAX;  // do this only once
      }
    }

    if (trow == nRows - 1) {
      lastTime_p = time + interval;
    }

    int array = int(100.0 * (baseline - int(baseline) + 0.001));
    int ant1 = int(baseline) / 256;
    int ant2 = int(baseline) - ant1 * 256;
    if (antIdFromNo.find(ant1) != antIdFromNo.end()) {
      ant1 = antIdFromNo[ant1];
    } else {
      *itsLog << LogIO::SEVERE << "Inconsistent input dataset: unknown ANTENNA_NO " << ant1
              << " in baseline used in UV_DATA table." << LogIO::EXCEPTION;
    }
    if (antIdFromNo.find(ant2) != antIdFromNo.end()) {
      ant2 = antIdFromNo[ant2];
    } else {
      *itsLog << LogIO::SEVERE << "Inconsistent input dataset: unknown ANTENNA_NO " << ant2
              << " in baseline used in UV_DATA table." << LogIO::EXCEPTION;
    }
    nAnt_p = max(nAnt_p, ant1 + 1);
    nAnt_p = max(nAnt_p, ant2 + 1);

    bool doConjugateVis = false;

    if (ant1 > ant2) {  // swap indices and multiply UVW by -1
      int tant = ant1;
      ant1 = ant2;
      ant2 = tant;
      uvw *= -1.;
      doConjugateVis = true;
    }

    // Convert U,V,W from units of seconds to meters
    uvw *= C::c;

    int count = 0;

    float test_baseline;
    memcpy(&test_baseline, fitsrow, sizeof(int));
    // cout << "*****TEST_BASELINE FITS=" << test_baseline << endl;

    memcpy(&test_baseline, table, sizeof(int));
    // cout << "*****TEST_BASELINE TABLE=" << test_baseline << endl;

    int new_baseline;
    memcpy(&new_baseline, static_cast<int*>(data_addr[iBsln]), sizeof(int));
    // cout << "*****NEW_BASELINE ADDR=" << new_baseline << endl;

    float visReal = 0.;
    float visImag = 0.;
    float visWeight = 1.;

    int nIF_p = 0;
    nIF_p = getIndex(coordType_p, "BAND");
    if (nIF_p >= 0) {
      nIF_p = nPixel_p(nIF_p);
    } else {
      nIF_p = 1;
    }

    double weightScale = visScl_p;
    if (itsCorrelat == "VLBA" && itsCorVer >= 4.17) weightScale *= interval;

    // cout <<"ifnomax ="<<max(1,nIF_p)<<endl;

    for (int ifno = 0; ifno < max(1, nIF_p); ifno++) {
      // BANDs go to separate rows in the MS
      ms.addRow();
      row++;
      putrow++;

      for (int chan = 0; chan < nChan; chan++) {
        for (int pol = 0; pol < nCorr; pol++) {
          memcpy(&visReal, (static_cast<float*>(data_addr[iFlux])) + count++, sizeof(float));
          //          if(count<9){
          //	    cout << "COUNT=" << count <<"ifno="<< ifno <<"chan="<< chan<<"pol="<< pol  << "
          // corrindex " << corrIndex_p[pol] << endl;
          //	  }
          // visReal *= tscal(iFlux);
          // visReal += tzero(iFlux);

          memcpy(&visImag, (static_cast<float*>(data_addr[iFlux])) + count++, sizeof(float));
          // visImag *= tscal(iFlux);
          // visImag += tzero(iFlux);
          //	  if(count<10){
          //	    cout<<"    visReal="<< visReal << "visImag="<< visImag<<endl;
          //	  }

          if (uv_data_hasWeights_p) {
            memcpy(&visWeight, (static_cast<float*>(data_addr[iFlux])) + count++, sizeof(float));
          } else if (iWeight >= 0) {
            memcpy(&visWeight, (static_cast<float*>(data_addr[iWeight])) + ifno * nStokes_p + pol,
                   sizeof(float));
          }

          // const Float wt = priGroup_p(count++);

          const int p = doConjugateVis ? corrSwapIndex_p[pol] : corrIndex_p[pol];

          if (visWeight <= 0.0) {
            weightSpec(p, chan) = -visWeight;
            flag(p, chan) = true;
          } else {
            weightSpec(p, chan) = visWeight;
            flag(p, chan) = false;
          }

          if (doConjugateVis) {  // need a conjugation to follow the ant1<=ant2 rule
            vis(p, chan) = Complex(visReal, visImag);  // NOTE: this means no conjugation of
                                                       // visibility because of FITS-IDI convention!
          } else {
            vis(p, chan) =
                Complex(visReal,
                        -visImag);  // NOTE: conjugation of visibility!
                                    // FITS-IDI convention is conjugate of AIPS and CASA convention!
          }
        }
      }

      // Apply digital corrections to data correlated with the DiFX
      // correlator as these have not been applied at the correlator.
      // Various constants have been taken from VLBA Scientific Memo
      // 12 as the DiFX tries to emulate the original VLBA FX
      // correlator as closely as possible.  Note that DiFX doesn't
      // suffer from saturation so the saturation correction is
      // omitted here.  DiFX currently doesn't support Hanning
      // weighting.
      //
      // The correction applied here matches what the AIPS FITLD task
      // does for DiFX-correlated data as closely as possible.  Two
      // notable differences in the implementation.  This code simply
      // uses the FFTPACK cosine tranform where FITLD implements its
      // own cosine tranform based on an FFT.  And this code simply
      // uses the expressions for rho_2 and rho_4 given in the
      // literature instead of using a lookup table.
      if (itsCorrelat == "DIFX" || itsCorrelat == "VLBA") {
        const double A = 5.36;
        const double H = 0.87890625;
        double bfacta, bfactc;
        double Rm, gamma, alfa, sat;
        double (*rho)(double) = NULL;

        if (digiLevels[ant1] == 4 && digiLevels[ant2] == 4) {
          Rm = 4.3048;
          alfa = 0.882518;
          gamma = 3.335875 * 64.0 / 63.0;
          rho = rho_4;
        } else if (digiLevels[ant1] == 2 && digiLevels[ant2] == 2) {
          Rm = 1.0;
          alfa = 2.0 / M_PI;
          gamma = 1.0 * 64.0 / 63.0;
          rho = rho_2;
        } else if ((digiLevels[ant1] == 2 && digiLevels[ant2] == 4) ||
                   (digiLevels[ant1] == 4 && digiLevels[ant2] == 2)) {
          Rm = 5.8784;
          alfa = 0.882518;
          gamma = 3.335875 * 64.0 / 63.0;
        } else {
          // Unsupported.  Assume a large number of levels (alpha =
          // 1.0) and trust the user is going to normalize the
          // visibilities (e.g. by running the accor task in CASA).
          Rm = 1.0 / (A * H);
          alfa = 1.0;
          gamma = 1.0;
        }

        if (itsVanVleck != 0.0) {
          alfa = 1.0;
          rho = NULL;
        }

        bfactc = (gamma * gamma) / (A * Rm * alfa * H);
        bfacta = (gamma * gamma) / (A * Rm * H);

        if (ant1 != ant2 || rho == NULL) {
          // Cross-correlations
          vis *= Complex(bfactc);
        } else {
          // Auto-correlations
          for (int p = 0; p < nCorr; p++) {
            if (corrProduct_p(0, p) == corrProduct_p(1, p)) {
              for (int chan = 0; chan < nChan; chan++) fftIn[chan] = bfacta * vis(p, chan).real();

              if (std::abs(fftIn[0]) < 1e-20) continue;

              // Extrapolate spectrum as this point has been thrown
              // away by the correlator.
              fftIn[nChan] = 2 * fftIn[nChan - 1] - fftIn[nChan - 2];

              // Cosine transform to lag domain
              redftPlan.Execute(fftIn.data(), fftOut.data());

              // Apply digital correction.
              for (int chan = 1; chan < nChan; chan++) {
                float wt = 1.0 - ((float)chan / nChan);
                fftOut[chan] = (wt * fftOut[0]) * rho(fftOut[chan] / (wt * fftOut[0]));
              }
              fftOut[nChan] = 0.0;

              // Cosine transform back to frequency domain
              redftPlan.Execute(fftOut.data(), fftIn.data());

              for (int chan = 0; chan < nChan; chan++) {
                if (itsCorrelat == "VLBA")
                  sat = 1.0 + (nCorr > 2 ? 0.25 : 0.125) * weightSpec(p, chan);
                else
                  sat = 1.0;

                vis(p, chan) = sat * fftIn[chan] / (2 * nChan);
              }
            } else {
              for (int chan = 0; chan < nChan; chan++) vis(p, chan) *= Complex(bfactc);
            }
          }
        }
      }

      if (weightyp_p == "CORRELAT") vis /= ((float)weightScale * weightSpec);

      // determine the spectralWindowId
      int spW = ifno;
      if (iFreq >= 0) {
        memcpy(&spW, (static_cast<int*>(data_addr[iFreq])), sizeof(int));
        spW *= (int)tscal(iFreq);
        spW += (int)tzero(iFreq);
        spW--;  // make 0-based
        if (nIF_p > 0) {
          spW *= nIF_p;
          spW += ifno;
        }
      }
      if (spW != lastSpW) {
        msc.dataDescId().put(putrow, spW);
        nSpW = max(nSpW, spW + 1);
        lastSpW = spW;
      }

      for (int chan = 0; chan < nChan; chan++) {
        for (int pol = 0; pol < nCorr; pol++) {
          const int p = corrIndex_p[pol];

          if (ant1 == ant2)
            weightSpec(p, chan) *= visScl_p * interval * effChBw(spW);
          else
            weightSpec(p, chan) *= visScl_p * 2 * interval * effChBw(spW);

          if (weightSpec(p, chan) > 0.0)
            sigmaSpec(p, chan) = 1.0f / sqrt(weightSpec(p, chan));
          else
            sigmaSpec(p, chan) = 1.0f;
        }
      }

      // fill in values for all the unused columns
      msc.feed1().put(putrow, 0);
      msc.feed2().put(putrow, 0);
      msc.flagRow().put(putrow, false);
      msc.processorId().put(putrow, -1);
      msc.observationId().put(putrow, 0);
      msc.stateId().put(putrow, -1);

      Vector<float> tmpValue(nCorr);
      tmpValue = 1.0;
      msc.sigma().put(putrow, tmpValue);
      tmpValue = 0.0;
      msc.weight().put(putrow, tmpValue);

      msc.interval().put(putrow, interval);
      msc.exposure().put(putrow, interval);
      msc.scanNumber().put(putrow, nScan);

      msc.data().put(putrow, vis);

      const Vector<float> sigma = partialMedians(sigmaSpec, IPosition(1, 1));
      const Vector<float> weight = partialMedians(weightSpec, IPosition(1, 1));
      msc.sigma().put(putrow, sigma);
      msc.weight().put(putrow, weight);

      if (uv_data_hasWeights_p) {
        msc.sigmaSpectrum().put(putrow, sigmaSpec);
        msc.weightSpectrum().put(putrow, weightSpec);
      }

      msc.flag().put(putrow, flag);
      msc.flagCategory().put(putrow, flagCat);

      bool rowFlag = allEQ(flag, true);
      msc.flagRow().put(putrow, rowFlag);

      msc.antenna1().put(putrow, ant1);
      msc.antenna2().put(putrow, ant2);
      msc.arrayId().put(putrow, array);
      msc.time().put(putrow, time);
      msc.timeCentroid().put(putrow, time + interval / 2.);
      msc.uvw().put(putrow, uvw);

      // store the sourceId
      int sourceId = 0;
      if (iSource >= 0) {
        // make 0-based
        memcpy(&sourceId, (static_cast<int*>(data_addr[iSource])), sizeof(int));
        sourceId *= (int)tscal(iSource);
        sourceId += (int)tzero(iSource);
        sourceId--;  // make 0-based
      }
      msc.fieldId().put(putrow, sourceId);
      nField = max(nField, sourceId + 1);
    }  // end for(ifno=0 ...
    meter.update((trow + 1) * 1.0);
  }  // end for(trow=0 ...

  // fill the receptorAngle with defaults, just in case there is no AN table
  receptorAngle_p = 0;
}

// fill Observation table
void FITSIDItoMS1::fillObsTables() {
  const FitsKeyword* kwp;
  Vector<double> times(2);

  if (firstMain) {
    ms_p.observation().addRow();
    std::string observer;
    observer = (kwp = kw(FITS::OBSERVER)) ? kwp->asString() : "unknown";
    RTrimInPlace(observer, ' ');
    MSObservationColumns msObsCol(ms_p.observation());
    msObsCol.observer().put(0, observer);
    std::string obscode;
    obscode = (kwp = kw("OBSCODE")) ? kwp->asString() : "";
    RTrimInPlace(obscode, ' ');
    msObsCol.project().put(0, obscode);
    std::string telescope = (kwp = kw(FITS::TELESCOP)) ? kwp->asString() : array_p;
    RTrimInPlace(telescope, ' ');
    if (telescope == "" || telescope == "unknown") {
      telescope = (kwp = kw("ARRNAM")) ? kwp->asString() : "unknown";
      RTrimInPlace(telescope, ' ');
    }
    msObsCol.telescopeName().put(0, telescope);
    msObsCol.scheduleType().put(0, "");

    // String date;
    // date = (kwp=kw(FITS::DATE_OBS)) ? kwp->asString() : "";
    // if (date=="") {
    //  try FITS::DATE instead
    //   (but this will find DATE-MAP which may not be correct...)
    //  date = (kwp=kw(FITS::DATE)) ? kwp->asString() : "";
    //}

    times(0) = startTime_p;
    times(1) = lastTime_p;  // time in the last record of the input data
                            // cout << "times=" << times(0) << "," << times(1)<< endl;
    msObsCol.timeRange().put(0, times);
    msObsCol.releaseDate().put(0, times(0));  // just use TIME_RANGE for now
    msObsCol.flagRow().put(0, false);
  } else {
    times = msc_p->observation().timeRange()(0);
    MSObservationColumns msObsCol(ms_p.observation());
    times(1) = lastTime_p;
    msObsCol.timeRange().put(0, times);
  }
  // Store all keywords from the first HISTORY keyword onwards in History table
  std::string date;
  date = (kwp = kw(FITS::DATE_OBS)) ? kwp->asString() : "";
  if (date == "") {
    date = (kwp = kw(FITS::DATE)) ? kwp->asString() : "";
  }
  if (date == "") date = "2000-01-01";
  MVTime timeVal;
  MEpoch::Types epochRef;
  FITSDateUtil::fromFITS(timeVal, epochRef, date, "UTC");
  double time = timeVal.second();

  std::string history = (kwp = kw(FITS::HISTORY)) ? kwp->comm() : "";
  RTrimInPlace(history, ' ');
  MSHistoryColumns msHisCol(ms_p.history());
  int row = -1;
  while (history != "") {
    ms_p.history().addRow();
    row++;
    msHisCol.observationId().put(row, 0);
    msHisCol.time().put(row, time);
    msHisCol.priority().put(row, "NORMAL");
    msHisCol.origin().put(row, "FITSIDItoMS1::fillObsTables");
    msHisCol.application().put(row, "ms");
    msHisCol.message().put(row, history);
    history = (kwp = nextkw()) ? kwp->comm() : "";
    RTrimInPlace(history, ' ');
  }
}

void FITSIDItoMS1::fillAntennaTable() {
  *itsLog << LogOrigin("FitsIDItoMS", "fillAntennaTable");
  TableRecord btKeywords = getKeywords();

  int nAnt = nrows();
  receptorAngle_p.resize(2 * nAnt);
  Vector<double> arrayXYZ(3);
  arrayXYZ = 0.0;
  if (!btKeywords.isDefined("ARRAYX") || !btKeywords.isDefined("ARRAYY") ||
      !btKeywords.isDefined("ARRAYZ")) {
    throw(AipsError("FITSIDItoMS: Illegal ANTENNA file: no antenna positions"));
  }
  arrayXYZ(0) = getKeywords().asdouble("ARRAYX");
  arrayXYZ(1) = getKeywords().asdouble("ARRAYY");
  arrayXYZ(2) = getKeywords().asdouble("ARRAYZ");

  *itsLog << LogIO::NORMAL << "number of antennas = " << nAnt << LogIO::POST;
  *itsLog << LogIO::NORMAL << "array ref pos = " << arrayXYZ << LogIO::POST;

  std::string srdate;
  if (btKeywords.isDefined("RDATE")) {
    srdate = btKeywords.asString("RDATE");
  }
  double gst = 0.0;
  if (btKeywords.isDefined("GSTIA0")) {
    gst = btKeywords.asdouble("GSTIA0") * C::degree;
  }
  double degpdy = 0.0;
  if (btKeywords.isDefined("DEGPDY")) {
    degpdy = btKeywords.asdouble("DEGPDY");
  }
  std::string timsys = "TAI";
  if (btKeywords.isDefined("TIMSYS")) {
    timsys = btKeywords.asString("TIMSYS");
    RTrimInPlace(timsys, ' ');
  }
  if (btKeywords.isDefined("TIMESYS")) {  // TIMESYS overrides TIMSYS
    timsys = btKeywords.asString("TIMESYS");
    RTrimInPlace(timsys, ' ');
  }
  std::string frame = "GEOCENTRIC";
  if (btKeywords.isDefined("FRAME")) {
    std::string myframe = btKeywords.asString("FRAME");
    RTrimInPlace(myframe, ' ');
    if (myframe != frame) {  // presently the only defined value is the default
      *itsLog << LogIO::WARN << "FRAME keyword in ARRAY_GEOMETRY table has unrecognized value \""
              << myframe << "\", will assume GEOCENTRIC." << LogIO::POST;
    }
  }

  MVTime timeVal;
  MEpoch::Types epochRef;
  FITSDateUtil::fromFITS(timeVal, epochRef, srdate, timsys);
  // convert to canonical form
  timsys = MEpoch::showType(epochRef);
  rdate = timeVal.second();  // MJD seconds
  std::string arrnam = "unknown";
  if (btKeywords.isDefined("ARRNAM")) {
    arrnam = btKeywords.asString("ARRNAM");
    RTrimInPlace(arrnam, ' ');
    if (array_p == "" || array_p == "unknown") {
      array_p = arrnam;
    } else {
      if (array_p != arrnam) {
        *itsLog << LogIO::SEVERE << "Conflicting observatory names: found " << arrnam << " and "
                << array_p << LogIO::POST;
      }
    }
  }
  if ((array_p == "" || array_p == "unknown") && btKeywords.isDefined("TELESCOP")) {
    arrnam = btKeywords.asString("TELESCOP");
    RTrimInPlace(arrnam, ' ');
    array_p = arrnam;
  }

  // store the time and frame keywords
  ms_p.antenna().rwKeywordSet().define(std::string("RDATE"), rdate);
  ms_p.antenna().rwKeywordSet().define(std::string("GSTIA0"), gst);
  ms_p.antenna().rwKeywordSet().define(std::string("DEGPDY"), degpdy);
  ms_p.antenna().rwKeywordSet().define(std::string("TIMESYS"), timsys);
  ms_p.antenna().rwKeywordSet().define(std::string("FRAME"), frame);

  // save value to set time reference frame elsewhere
  timsys_p = timsys;

  float diameter = 0.;  // default (meaning "not set")

  Table anTab = oldfullTable("");

  MSAntennaColumns& ant(msc_p->antenna());
  ScalarColumn<std::string> name(anTab, "ANNAME");
  ArrayColumn<double> antXYZ(anTab, "STABXYZ");
  ArrayColumn<float> dantXYZ(anTab, "DERXYZ");
  // following is for space-born telescope
  // ScalarColumn<Int> orbp(anTab,"ORBPARM");
  ScalarColumn<int> anNo(anTab, "NOSTA");
  ScalarColumn<int> mntid(anTab, "MNTSTA");
  ArrayColumn<float> offset(anTab, "STAXOF");
  ScalarColumn<float> diam;
  if (anTab.tableDesc().isColumn("DIAMETER")) {
    diam.attach(anTab, "DIAMETER");  // this column is optional
  } else {
    if (arrnam == "ATCA") diameter = 22.;
    if (arrnam == "SMA") diameter = 6.;
    *itsLog << LogIO::WARN
            << "ARRAY_GEOMETRY input table does not contain dish DIAMETER column.\n Will assume "
               "default diameter for TELESCOPE "
            << arrnam << " which is " << diameter << " m." << LogIO::POST;
  }

  // All "VLBI" (==arrayXYZ<1000) requires y-axis reflection:
  //  (ATCA looks like "VLBI" in UVFITS, but is already correct)
  // bool doVLBIRefl= ((array_p!="ATCA") && allLE(abs(arrayXYZ),1000.0));

  // continue definition of antenna number to antenna id mapping
  for (int inRow = 0; inRow < nAnt; inRow++) {
    int ii = anNo(inRow);
    if (antIdFromNo.find(ii) == antIdFromNo.end()) {
      int sz = antIdFromNo.size();
      antIdFromNo[ii] = sz;  // append assuming uniqueness
      *itsLog << LogIO::NORMAL << "   antenna_no " << ii << " -> antenna ID " << antIdFromNo[ii]
              << endl;
    }
  }

  // add antenna info to table (TT)
  ant.setPositionRef(MPosition::ITRF);

  // take into account that the ANTENNA table may already contain rows
  int newRows = antIdFromNo.size() - ms_p.antenna().nrow();
  ms_p.antenna().addRow(newRows);

  int row = 0;
  for (int i = 0; i < newRows; i++) {
    row = antIdFromNo[anNo(i)];

    if (diam.isNull()) {  // no DIAMETER column available
      ant.dishDiameter().put(row, diameter);
    } else {
      ant.dishDiameter().put(row, diam(i));
    }
    std::string mount;
    switch (mntid(i)) {
      case 0:
        mount = "ALT-AZ";
        break;
      case 1:
        mount = "EQUATORIAL";
        break;
      case 2:
        mount = "ORBITING";
        break;
      case 3:
        mount = "X-Y";
        break;
      case 4:
        mount = "ALT-AZ+NASMYTH-R";
        break;
      case 5:
        mount = "ALT-AZ+NASMYTH-L";
        break;
      case 6:
        mount = "ALT-AZ+BWG-R";
        break;
      case 7:
        mount = "ALT-AZ+BWG-L";
        break;
      default:
        mount = "UNKNOWN";
        break;
    }
    ant.flagRow().put(row, false);
    ant.mount().put(row, mount);
    std::string temps = ValueToString(anNo(i));
    if (anNo(i) < 10) {
      temps = "0" + temps;
    }
    if (name(i) == "") {
      ant.name().put(row, "ANT" + temps);
      ant.station().put(row, arrnam + ":" + temps);
    } else {
      ant.name().put(row, name(i));
      ant.station().put(row, name(i));
    }
    Vector<float> tempf = offset(i);
    Vector<double> tempd(3);
    for (int j = 0; j < 3; j++) tempd[j] = tempf[j];
    ant.offset().put(row, tempd);

    ant.type().put(row, "GROUND-BASED");

    // Do UVFITS-dependent position corrections:
    // ArrayColumn antXYZ(i) may need coord transform; do it in corXYZ:
    Vector<double> corXYZ = antXYZ(i);
    /***
         // If nec, rotate coordinates out of local VLA frame to ITRF
         if ( doVLARot ) corXYZ=product(posRot,corXYZ);

         // If nec, reflect y-coord to yield right-handed geocentric:
         if ( doVLBIRefl ) corXYZ(1)=-corXYZ(1);
    ***/
    ant.position().put(row, arrayXYZ + corXYZ);
  }
  // store these items in non-standard keywords for now
  ant.name().rwKeywordSet().define("ARRAY_NAME", arrnam);
  ant.position().rwKeywordSet().define("ARRAY_POSITION", arrayXYZ);
}

void FITSIDItoMS1::fillFeedTable() {
  MSFeedColumns& msfc(msc_p->feed());

  ConstFitsKeywordList& kwl = kwlist();
  const FitsKeyword* fkw;
  std::string kwname;
  kwl.first();
  int nIF = 1;
  int nPcal = 0;
  while ((fkw = kwl.next())) {
    kwname = fkw->name();
    if (kwname == "NO_STKD") {
      // noSTKD = fkw->asInt();
      // cout << kwname << "=" << noSTKD << endl;
    }
    if (kwname == "STK_1") {
      // firstSTK = fkw->asInt();
      // cout << kwname << "=" << firstSTK << endl;
    }
    if (kwname == "NO_BAND") {
      nIF = fkw->asInt();
      // cout << kwname << "=" << nIF << endl;
    }
    if (kwname == "NOPCAL") {
      nPcal = fkw->asInt();
      // cout << kwname << "=" << nPcal << endl;
    }
  }

  // access fitsidi AN table
  Table anTab = oldfullTable("");
  ScalarColumn<double> time(anTab, "TIME");
  ScalarColumn<float> timeint;
  ScalarColumn<double> timeintd;
  try {
    timeint.attach(anTab, "TIME_INTERVAL");
  } catch (std::exception&) {
    timeintd.attach(anTab, "TIME_INTERVAL");
    *itsLog
        << LogIO::NORMAL
        << "Note: this ANTENNA table uses double precision for TIME_INTERVAL. Convention is single."
        << LogIO::POST;
  }
  ScalarColumn<std::string> name(anTab, "ANNAME");
  ScalarColumn<int> anNo(anTab, "ANTENNA_NO");
  ScalarColumn<int> array(anTab, "ARRAY");
  ScalarColumn<int> fqid(anTab, "FREQID");
  ScalarColumn<int> digLev(anTab, "NO_LEVELS");
  ScalarColumn<std::string> poltya(anTab, "POLTYA");
  ScalarColumn<std::string> poltyb(anTab, "POLTYB");

  // if the values for all bands are the same, POLAA, POLAB, POLCALA and POLCALB can be scalar
  bool POLAisScalar = false;
  ArrayColumn<float> polaa;
  ArrayColumn<float> polab;
  ScalarColumn<float> polaaS;
  ScalarColumn<float> polabS;
  try {
    polaa.attach(anTab, "POLAA");
    polab.attach(anTab, "POLAB");
  } catch (std::exception& x) {
    polaaS.attach(anTab, "POLAA");
    polabS.attach(anTab, "POLAB");
    POLAisScalar = true;
    *itsLog << LogIO::NORMAL << "Treating POLAA and POLAB columns in input ANTENNA table as scalar,"
            << endl
            << " i.e. using same value for all bands." << LogIO::POST;
  }

  ArrayColumn<float> polcala;
  ArrayColumn<float> polcalb;
  if (nPcal > 0) {
    if (anTab.tableDesc().isColumn("POLCALA") && anTab.tableDesc().isColumn("POLCALB")) {
      polcala.attach(anTab, "POLCALA");
      polcalb.attach(anTab, "POLCALB");
    } else {
      *itsLog << LogIO::WARN << "POLCALA and/or POLCALB column is missing in ANTENNA table."
              << LogIO::POST;
    }
  }

  //  ArrayColumn<Float> beamfwhm(anTab, "BEAMFWHM"); // this column is optional and there is
  //  presently
  // no place for this information in the MS
  Matrix<Complex> polResponse(2, 2);
  polResponse = 0.;
  polResponse(0, 0) = polResponse(1, 1) = 1.;
  Matrix<double> offset(2, 2);
  offset = 0.;
  int nAnt = anTab.nrow();
  // cout <<"nAnt="<<nAnt<<", nIF="<< nIF;
  Vector<double> position(3);
  position = 0.;
  Vector<std::string> polType(2);
  receptorAngle_p = 0;
  receptorAngle_p.resize(2 * nAnt * nIF);
  if (POLAisScalar) {
    Vector<float> polanga(nAnt);
    Vector<float> polangb(nAnt);
    polaaS.getColumn(polanga);
    polabS.getColumn(polangb);
    for (int i = 0; i < nAnt; i++) {
      for (int j = 0; j < nIF; j++) {
        int k = (i * nIF + j);
        receptorAngle_p(2 * k + 0) = static_cast<double>(polanga[i]) * C::degree;
        receptorAngle_p(2 * k + 1) = static_cast<double>(polangb[i]) * C::degree;
      }
    }
  } else {
    Matrix<float> polanga(nIF, nAnt);
    Matrix<float> polangb(nIF, nAnt);
    polaa.getColumn(polanga);
    polab.getColumn(polangb);
    for (int i = 0; i < nAnt; i++) {
      for (int j = 0; j < nIF; j++) {
        int k = (i * nIF + j);
        receptorAngle_p(2 * k + 0) = static_cast<double>(polanga(j, i)) * C::degree;
        receptorAngle_p(2 * k + 1) = static_cast<double>(polangb(j, i)) * C::degree;
      }
    }
  }
  // Double testval=1.0;

  // start/continue definition of antenna number to ID mapping in case this table is read before the
  // MS Antenna table is filled
  for (int inRow = 0; inRow < nAnt; inRow++) {
    int ii = anNo(inRow);
    if (antIdFromNo.find(ii) == antIdFromNo.end()) {
      int sz = antIdFromNo.size();
      antIdFromNo[ii] = sz;  // append assuming uniqueness
      *itsLog << LogIO::NORMAL << "   antenna_no " << ii << " -> antenna ID " << antIdFromNo[ii]
              << endl;
    }
  }

  // record number of digitizer levels for each antenna
  for (int inRow = 0; inRow < nAnt; inRow++) {
    digiLevels[antIdFromNo[anNo(inRow)]] = digLev(inRow);
    if (itsCorrelat == "DIFX" && digLev(inRow) != 2 && digLev(inRow) != 4) {
      *itsLog << LogIO::SEVERE << "unsupported number of digitizer levels for ANTENNA_NO "
              << anNo(inRow) << "." << endl
              << " Digital corrections and amplitude scaling will not be applied to" << endl
              << " baselines involving this antenna." << LogIO::POST;
    }
  }

  // fill the feed table
  int outRow = -1;
  for (int inRow = 0; inRow < nAnt; inRow++) {
    for (int inIF = 0; inIF < nIF; inIF++) {
      int k = inRow * nIF + inIF;
      ms_p.feed().addRow();
      outRow++;
      if (antIdFromNo.find(anNo(inRow)) != antIdFromNo.end()) {
        msfc.antennaId().put(outRow, antIdFromNo[anNo(inRow)]);
      } else {
        *itsLog << LogIO::SEVERE << "Internal error: no mapping for ANTENNA_NO " << anNo(inRow)
                << LogIO::EXCEPTION;
      }
      msfc.beamId().put(outRow, -1);
      msfc.feedId().put(outRow, 0);  // only one feed ID == 0
      if (!timeint.isNull()) {
        msfc.interval().put(outRow, timeint(inRow) * C::day);
      } else {  // use the double version instead
        msfc.interval().put(outRow, timeintd(inRow) * C::day);
      }
      //    msfc.phasedFeedId().put(outRow,-1);
      // msfc.spectralWindowId().put(outRow,-1); // all
      msfc.spectralWindowId().put(outRow, inIF);
      // msfc.time().put(outRow,0.);
      msfc.time().put(outRow, time(inRow) * C::day);
      msfc.numReceptors().put(outRow, 2);
      msfc.beamOffset().put(outRow, offset);
      polType(0) = poltya(inRow);
      polType(1) = poltyb(inRow);
      msfc.polarizationType().put(outRow, polType);
      msfc.polResponse().put(outRow, polResponse);
      msfc.position().put(outRow, position);
      // msfc.receptorAngle().put(outRow,receptorAngle_p(Slice(2*outRow,2)));
      msfc.receptorAngle().put(outRow, receptorAngle_p(Slice(2 * k, 2)));
    }
  }
}

// method for filling Spectral window table.
void FITSIDItoMS1::fillSpectralWindowTable() {
  MSSpWindowColumns& msSpW(msc_p->spectralWindow());
  MSDataDescColumns& msDD(msc_p->dataDescription());
  MSPolarizationColumns& msPol(msc_p->polarization());

  ConstFitsKeywordList& kwl = kwlist();
  const FitsKeyword* kw;
  std::string kwname;
  int nCorr = 1;
  int nIF_p = 0;
  int nChan = 0;
  double zeroRefFreq = 0.0;
  double refChan = 0.0;
  kwl.first();
  while ((kw = kwl.next())) {
    kwname = kw->name();
    if (kwname == "NO_STKD") {
      nCorr = kw->asInt();
    }
    if (kwname == "NO_BAND") {
      nIF_p = kw->asInt();
      // cout << "nIF_p=" << nIF_p << endl;
    }
    if (kwname == "NO_CHAN") {
      nChan = kw->asInt();
      // cout << "nChan=" << nChan << endl;
    }
    if (kwname == "REF_FREQ") {
      zeroRefFreq = kw->asDouble();
      // cout << "zeroRefFreq=" << zeroRefFreq << endl;
    }
    if (kwname == "REF_PIXL") {
      refChan = kw->asDouble();
      // cout << "refChan=" << refChan << endl;
    }
  }

  //  Int iFreq = getIndex(coordType_p, "FREQ");
  //  Int nChan = nPixel_p(iFreq);
  //  Int nCorr = nPixel_p(getIndex(coordType_p,"STOKES"));

  // fill out the polarization info (only single entry allowed in fits input)
  corrType_p = 1;
  corrProduct_p = 0;
  ms_p.polarization().addRow();
  msPol.numCorr().put(0, nCorr);
  msPol.corrType().put(0, corrType_p);
  msPol.corrProduct().put(0, corrProduct_p);
  msPol.flagRow().put(0, false);

  // access fitsidi FQ table
  // Table fqTab=bt.fullTable("",Table::Scratch);
  Table fqTab = oldfullTable("");
  int nRow = fqTab.nrow();
  ScalarColumn<int> colFqid(fqTab, "FREQID");
  Matrix<double> ifFreq(nIF_p, nRow);
  Matrix<float> chWidth(nIF_p, nRow);
  Matrix<float> totalBandwidth(nIF_p, nRow);
  Matrix<int> sideband(nIF_p, nRow);
  // cout << "nIF_p=" << nIF_p << endl;
  // cout << "nRow=" << nRow << endl;

  int nSpW = nIF_p * nRow;
  effChBw.resize(nSpW);
  nFreqid_p = nRow;

  // The type of the column changes according to the number of entries
  if (nIF_p == 1) {
    ScalarColumn<double> colIFFreq(fqTab, "BANDFREQ");
    ScalarColumn<float> colChWidth(fqTab, "CH_WIDTH");
    ScalarColumn<float> colTotalBW(fqTab, "TOTAL_BANDWIDTH");
    ScalarColumn<int> colSideBand(fqTab, "SIDEBAND");

    for (int i = 0; i < nRow; i++) {
      ifFreq(0, i) = colIFFreq(i);
      chWidth(0, i) = colChWidth(i);
      totalBandwidth(0, i) = colTotalBW(i);
      sideband(0, i) = colSideBand(i);
    }
  } else {
    ArrayColumn<double> colIFFreq(fqTab, "BANDFREQ");
    ArrayColumn<float> colChWidth(fqTab, "CH_WIDTH");
    ArrayColumn<float> colTotalBW(fqTab, "TOTAL_BANDWIDTH");
    ArrayColumn<int> colSideBand(fqTab, "SIDEBAND");

    colIFFreq.getColumn(ifFreq);
    colChWidth.getColumn(chWidth);
    colTotalBW.getColumn(totalBandwidth);
    colSideBand.getColumn(sideband);
  }

  for (int spw = 0; spw < nSpW; spw++) {
    ms_p.spectralWindow().addRow();
    ms_p.dataDescription().addRow();
    msDD.spectralWindowId().put(spw, spw);
    // msDD.polarizationId().put(spw,0);
    msDD.flagRow().put(spw, false);
    int ifc = 0;
    int freqGroup = 0;
    if (nIF_p > 0) {
      ifc = spw % nIF_p;
      freqGroup = spw / nIF_p;
    }
    int fqRow = spw / max(1, nIF_p);
    // if (fqRow != colFrqSel(fqRow)-1)
    if (fqRow != colFqid(fqRow) - 1)
      *itsLog << LogIO::WARN << "Trouble interpreting FQ table, ids may be wrong" << LogIO::POST;
    msSpW.name().put(spw, "none");
    msSpW.ifConvChain().put(spw, ifc);
    msSpW.numChan().put(spw, nChan);
    // Double refChan = refPix_p(iFreq);
    // Double refFreq=refVal_p(iFreq)+ifFreq(ifc,fqRow);
    double refFreq = zeroRefFreq + ifFreq(ifc, fqRow);
    double chanBandwidth = chWidth(ifc, fqRow);
    Vector<double> chanFreq(nChan), resolution(nChan);
    for (int i = 0; i < nChan; i++) {
      chanFreq(i) = refFreq + (i + 1 - refChan) * chanBandwidth;
    }
    effChBw(spw) = abs(chanBandwidth);
    resolution = abs(chanBandwidth);
    msSpW.chanFreq().put(spw, chanFreq);
    msSpW.chanWidth().put(spw, resolution);
    msSpW.effectiveBW().put(spw, resolution);
    msSpW.refFrequency().put(spw, refFreq);
    msSpW.resolution().put(spw, resolution);
    msSpW.totalBandwidth().put(spw, totalBandwidth(ifc, fqRow));
    msSpW.netSideband().put(spw, sideband(ifc, fqRow));
    msSpW.freqGroup().put(spw, freqGroup);
    msSpW.freqGroupName().put(spw, "none");
    msSpW.flagRow().put(spw, false);
    // set the reference frames for frequency
    freqsys_p = MFrequency::TOPO;
    msSpW.measFreqRef().put(spw, freqsys_p);
  }
}

// method to fill Field Table
void FITSIDItoMS1::fillFieldTable() {
  *itsLog << LogOrigin("FitsIDItoMS()", "fillFieldTable");
  MSFieldColumns& msField(msc_p->field());
  // Table suTab=bt.fullTable("",Table::Scratch);
  Table suTab = oldfullTable("");

  // access the columns in source FITS-IDI subtable
  ScalarColumn<int> id;
  if (suTab.tableDesc().isColumn("SOURCE_ID")) {
    id.attach(suTab, "SOURCE_ID");
  } else if (suTab.tableDesc().isColumn("ID_NO.")) {
    *itsLog << LogIO::NORMAL
            << "No SOURCE_ID column in input SOURCE table. Using deprecated ID_NO column."
            << LogIO::POST;
    id.attach(suTab, "ID_NO.");
  } else {
    throw(AipsError("No SOURCE_ID column in input SOURCE table."));
  }

  ScalarColumn<std::string> name(suTab, "SOURCE");
  ScalarColumn<int> qual(suTab, "QUAL");
  ScalarColumn<std::string> code(suTab, "CALCODE");
  ScalarColumn<int> fqid(suTab, "FREQID");

  // if the values are the same for all bands, the flux, alpha, freqoff, sysvel, and restfreq
  // columns can be scalar
  ArrayColumn<float> iflux;
  ArrayColumn<float> qflux;
  ArrayColumn<float> uflux;
  ArrayColumn<float> vflux;
  ArrayColumn<float> alpha;
  ArrayColumn<float> foffset;
  ArrayColumn<double> foffsetD;
  ArrayColumn<double> sysvel;
  ArrayColumn<double> restfreq;

  ScalarColumn<float> ifluxS;
  ScalarColumn<float> qfluxS;
  ScalarColumn<float> ufluxS;
  ScalarColumn<float> vfluxS;
  ScalarColumn<float> alphaS;
  ScalarColumn<float> foffsetS;
  ScalarColumn<double> foffsetSD;
  ScalarColumn<double> sysvelS;
  ScalarColumn<double> restfreqS;

  try {                            // try array column first
    iflux.attach(suTab, "IFLUX");  // I (Jy)
    qflux.attach(suTab, "QFLUX");  // Q
    uflux.attach(suTab, "UFLUX");  // U
    vflux.attach(suTab, "VFLUX");  // V
    alpha.attach(suTab, "ALPHA");  // sp. index
    try {
      foffset.attach(suTab, "FREQOFF");  // fq. offset
    } catch (std::exception& x) {
      foffsetD.attach(suTab, "FREQOFF");  // fq. offset
      *itsLog << LogIO::NORMAL << "Column FREQOFF is Double but should be Float." << LogIO::POST;
    }
    sysvel.attach(suTab, "SYSVEL");      // sys vel. (m/s)
    restfreq.attach(suTab, "RESTFREQ");  // rest freq. (hz)
  } catch (std::exception& x) {
    ifluxS.attach(suTab, "IFLUX");  // I (Jy)
    qfluxS.attach(suTab, "QFLUX");  // Q
    ufluxS.attach(suTab, "UFLUX");  // U
    vfluxS.attach(suTab, "VFLUX");  // V
    alphaS.attach(suTab, "ALPHA");  // sp. index
    try {
      foffsetS.attach(suTab, "FREQOFF");  // fq. offset
    } catch (std::exception& x) {
      foffsetSD.attach(suTab, "FREQOFF");  // fq. offset
      *itsLog << LogIO::NORMAL << "Column FREQOFF is Double but should be Float." << LogIO::POST;
    }
    sysvelS.attach(suTab, "SYSVEL");      // sys vel. (m/s)
    restfreqS.attach(suTab, "RESTFREQ");  // rest freq. (hz)
    *itsLog << LogIO::NORMAL
            << "Treating ?FLUX, ALPHA, FREQOFF, SYSVEL, and RESTFREQ columns in input SOURCE table "
               "as scalar,"
            << endl
            << " i.e. using same value for all bands." << LogIO::POST;
  }

  ScalarColumn<double> ra(suTab, "RAEPO");    // degrees
  ScalarColumn<double> dec(suTab, "DECEPO");  // degrees
  ScalarColumn<std::string> equinox;
  ScalarColumn<double> epoch;  // years, alternative for equinox
  if (suTab.tableDesc().isColumn("EQUINOX")) {
    equinox.attach(suTab, "EQUINOX");  // string
  } else if (suTab.tableDesc().isColumn("EPOCH")) {
    epoch.attach(suTab, "EPOCH");
  }
  ScalarColumn<double> raapp(suTab, "RAAPP");          // degrees
  ScalarColumn<double> decapp(suTab, "DECAPP");        // degrees
  ScalarColumn<std::string> veltype(suTab, "VELTYP");  //
  ScalarColumn<std::string> veldef(suTab, "VELDEF");   //
  ScalarColumn<double> pmra(suTab, "PMRA");            // deg/day
  ScalarColumn<double> pmdec(suTab, "PMDEC");          // deg/day
  ScalarColumn<float> pllx(suTab, "PARALLAX");         // arcsec

  // if (Int(suTab.nrow())<nField) {
  //   *itsLog << LogIO::NORMAL
  //      << "Input Source id's not sequential, adding empty rows in output"
  //      << LogIO::POST;
  // }
  int outRow = -1;
  // cout << "epoch(fillFieldTable) = " << epoch(0) << endl;
  //  set the DIRECTION MEASURE REFERENCE for appropriate columns
  MDirection::Types epochRefZero = MDirection::J2000;
  if (equinox.isNull()) {
    if (nearAbs(epoch(0), 1950.0, 0.01)) {
      epochRefZero = MDirection::B1950;
    }
  } else {
    if (StringContains(equinox(0), "1950.0B")) {
      epochRefZero = MDirection::B1950;
    }
  }
  msc_p->setDirectionRef(epochRefZero);
  for (int inRow = 0; inRow < (int)suTab.nrow(); inRow++) {
    if (id(inRow) < 1) {
      *itsLog << LogIO::WARN << "Input source id < 1, invalid source id!" << LogIO::POST;
    }
    int fld = id(inRow) - 1;
    // temp. fix for wrong source id in sma data
    if (fld == -2) fld = fld + 2;

    // add empty rows until the row number in the output matches the source id
    while (fld > outRow) {
      // Append a flagged, empty row to the FIELD table
      ms_p.field().addRow();
      outRow++;
      Vector<MDirection> nullDir(1);
      nullDir(0).set(MVDirection(0.0, 0.0), MDirection::Ref(epochRefZero));
      msField.phaseDirMeasCol().put(outRow, nullDir);
      msField.delayDirMeasCol().put(outRow, nullDir);
      msField.referenceDirMeasCol().put(outRow, nullDir);
      msField.flagRow().put(outRow, true);
    }

    msField.sourceId().put(fld, -1);  // source table not yet filled in
    msField.code().put(fld, code(inRow));
    msField.name().put(fld, name(inRow));
    int numPoly = 0;
    // cout << "pmra = "<< pmra(inRow)<< endl;
    // cout << "pmdec = "<< pmdec(inRow) << endl;
    // cout << "abs(pmra) = "<< abs(pmra(inRow)) << endl;
    // cout << "abs(pmdec) = "<< abs(pmdec(inRow)) <<endl;

    if (!nearAbs(pmra(inRow), 0.0) || !nearAbs(pmdec(inRow), 0.0)) {
      if (abs(pmra(inRow)) > 1000.0 || abs(pmdec(inRow)) > 1000.0) {
        *itsLog << LogIO::WARN << " unreasonably large proper motion parameter(s)"
                << " (> 1000 deg/day)! Check input data." << LogIO::POST;
      } else {
        numPoly = 1;
      }
    }

    // The code below will write the direction in B1950 or J2000 coordinates if
    // the direction is constant. However it will use apparent Coordinates (I
    // am not sure if this means APP, JTRUE, BTRUE or what), if the proper
    // motion is non-zero. In all cases the time will be the date of the start
    // of the observation.
    MDirection::Types epochRef = MDirection::APP;
    MVDirection refDir;
    if (numPoly == 0) {
      if (equinox.isNull()) {
        if (near(epoch(inRow), 2000.0, 0.01)) {
          epochRef = MDirection::J2000;
        } else if (numPoly == 0 && nearAbs(epoch(inRow), 1950.0, 0.01)) {
          epochRef = MDirection::B1950;
        } else {
          *itsLog << " Cannot handle epoch in SU table: " << epoch(inRow) << LogIO::EXCEPTION;
        }
      } else {  // have equinox
        if (StringContains(equinox(inRow), "J2000")) {
          epochRef = MDirection::J2000;
        } else if (numPoly == 0 && StringContains(equinox(inRow), "1950.0B")) {
          epochRef = MDirection::B1950;
        } else {
          *itsLog << " Cannot handle equinox in SU table: " << equinox(inRow) << LogIO::EXCEPTION;
        }
      }
      refDir = MVDirection(ra(inRow) * C::degree, dec(inRow) * C::degree);
    } else {
      // for numPoly!=0, use apparent direction.
      // Need to define 'frame' to use APP.  frame needs the observatory
      // positions and time of observation (can be obtained from RDATE in
      // Fits key). At this momonet, use J2000.
      epochRef = MDirection::J2000;
      refDir = MVDirection(raapp(inRow) * C::degree, decapp(inRow) * C::degree);
    }
    Vector<MDirection> radecMeas(numPoly + 1);
    radecMeas(0).set(refDir, MDirection::Ref(epochRef));
    if (numPoly == 1) {
      radecMeas(1).set(
          MVDirection(pmra(inRow) * C::degree / C::day, pmdec(inRow) * C::degree / C::day),
          MDirection::Ref(epochRef));
    }

    // time will be filled later (once Observation Table is filled)
    // at this moment just put 0.0.

    msField.time().put(fld, 0.0);
    msField.numPoly().put(fld, numPoly);
    msField.delayDirMeasCol().put(fld, radecMeas);
    msField.phaseDirMeasCol().put(fld, radecMeas);
    msField.referenceDirMeasCol().put(fld, radecMeas);
    msField.flagRow().put(fld, false);
  }
}

bool FITSIDItoMS1::fillCorrelatorModelTable() {
  *itsLog << LogOrigin("FitsIDItoMS()", "fillCorrelatorModelTable");
  //  MSCorrelatorModelColumns& msCorrMod(msc_p->correlatorModel());
  *itsLog << LogIO::WARN << "not yet implemented" << LogIO::POST;

  Table imTab = oldfullTable("");

  return true;
}

bool FITSIDItoMS1::fillSysCalTable() {
  *itsLog << LogOrigin("FitsIDItoMS()", "fillSysCalTable");
  MSSysCalColumns& msSysCal(msc_p->sysCal());

  ConstFitsKeywordList& kwl = kwlist();
  const FitsKeyword* fkw;
  std::string kwname;
  kwl.first();
  int nIF = 1;
  while ((fkw = kwl.next())) {
    kwname = fkw->name();
    if (kwname == "NO_BAND") {
      nIF = fkw->asInt();
    }
  }

  int nVal = nrows();
  bool dualPol = false;
  bool TSYSisScalar = false;

  Table tyTab = oldfullTable("");
  ScalarColumn<double> time(tyTab, "TIME");
  ScalarColumn<float> timeint(tyTab, "TIME_INTERVAL");
  ScalarColumn<int> anNo(tyTab, "ANTENNA_NO");
  ArrayColumn<float> tsys_1;
  ArrayColumn<float> tsys_2;
  ScalarColumn<float> tsys_1S;
  ScalarColumn<float> tsys_2S;
  try {
    tsys_1.attach(tyTab, "TSYS_1");
    if (tyTab.tableDesc().isColumn("TSYS_2")) {
      tsys_2.attach(tyTab, "TSYS_2");  // this column is optional
      dualPol = true;
    }
  } catch (std::exception&) {
    tsys_1S.attach(tyTab, "TSYS_1");
    if (tyTab.tableDesc().isColumn("TSYS_2")) {
      tsys_2S.attach(tyTab, "TSYS_2");  // this column is optional
      dualPol = true;
    }
    TSYSisScalar = true;
    if (nIF > 1) {
      *itsLog << LogIO::NORMAL
              << "Treating TSYS_1 and TSYS_2 columns in input SYSTEM_TEMPERATURE table as scalar,"
              << endl
              << " i.e. using same value for all bands." << LogIO::POST;
    }
  }
  Vector<float> tsys(dualPol ? 2 : 1);

  int outRow = -1;
  for (int inRow = 0; inRow < nVal; inRow++) {
    for (int inIF = 0; inIF < nIF; inIF++) {
      ms_p.sysCal().addRow();
      outRow++;
      if (antIdFromNo.find(anNo(inRow)) != antIdFromNo.end()) {
        msSysCal.antennaId().put(outRow, antIdFromNo[anNo(inRow)]);
      } else {
        *itsLog << LogIO::SEVERE << "Internal error: no mapping for ANTENNA_NO " << anNo(inRow)
                << LogIO::EXCEPTION;
      }
      msSysCal.feedId().put(outRow, 0);  // only one feed ID == 0
      msSysCal.time().put(outRow, time(inRow) * C::day + rdate);
      msSysCal.interval().put(outRow, timeint(inRow) * C::day);
      msSysCal.spectralWindowId().put(outRow, inIF);
      if (TSYSisScalar) {
        tsys(0) = tsys_1S(inRow);
        if (dualPol) tsys(1) = tsys_2S(inRow);
      } else {
        tsys(0) = tsys_1(inRow)(IPosition(1, inIF));
        if (dualPol) tsys(1) = tsys_2(inRow)(IPosition(1, inIF));
      }
      msSysCal.tsys().put(outRow, tsys);
    }
  }

  return true;
}

bool FITSIDItoMS1::fillFlagCmdTable() {
  *itsLog << LogOrigin("FitsIDItoMS()", "fillFlagCmdTable");
  MSFlagCmdColumns& msFlagCmd(msc_p->flagCmd());

  ConstFitsKeywordList& kwl = kwlist();
  const FitsKeyword* fkw;
  std::string kwname;
  kwl.first();
  int noSTKD = 0;
  int firstSTK = -1;
  int nIF = 1;
  while ((fkw = kwl.next())) {
    kwname = fkw->name();
    if (kwname == "NO_STKD") {
      noSTKD = fkw->asInt();
      // cout << kwname << "=" << noSTKD << endl;
    }
    if (kwname == "STK_1") {
      firstSTK = fkw->asInt();
      // cout << kwname << "=" << firstSTK << endl;
    }
    if (kwname == "NO_BAND") {
      nIF = fkw->asInt();
      // cout << kwname << "=" << nIF << endl;
    }
  }

  const char* stokes[] = {"RR", "LL", "RL", "LR", "XX", "YY", "XY", "YX"};
  if (firstSTK >= 0 || noSTKD < 1 || noSTKD > 4 || firstSTK - noSTKD < -9) {
    *itsLog << LogIO::SEVERE << "Unsupported stokes STK_1 " << firstSTK << "NO_STKD" << noSTKD
            << LogIO::EXCEPTION;
  }

  int nVal = nrows();

  Table flagTab = oldfullTable("");
  ScalarColumn<int> srcid(flagTab, "SOURCE_ID");
  ScalarColumn<int> array(flagTab, "ARRAY");
  ArrayColumn<int> ants(flagTab, "ANTS");
  ScalarColumn<int> fqid(flagTab, "FREQID");
  ArrayColumn<float> timerang(flagTab, "TIMERANG");
  bool BANDSisScalar = false;
  ArrayColumn<int> bands;
  ScalarColumn<int> bandsS;
  ArrayColumn<int> chans(flagTab, "CHANS");
  ArrayColumn<int> pflags(flagTab, "PFLAGS");
  ScalarColumn<std::string> reason(flagTab, "REASON");
  ScalarColumn<int> severity(flagTab, "SEVERITY");

  try {
    bands.attach(flagTab, "BANDS");
  } catch (std::exception& x) {
    bandsS.attach(flagTab, "BANDS");
    BANDSisScalar = true;
  }

  int outRow = -1;
  for (int inRow = 0; inRow < nVal; inRow++) {
    // Check whether flag specification is supported; skip row if it isn't.
    if (array(inRow) != 0) {
      *itsLog << LogIO::SEVERE << "Flagging by array number not supported" << LogIO::POST;
      continue;
    }

    // Check antenna numbers; fail if there are inconsistencies.
    int ant1 = ants(inRow)(IPosition(1, 0));
    int ant2 = ants(inRow)(IPosition(1, 1));
    if (ant1 != 0 && antIdFromNo.find(ant1) == antIdFromNo.end()) {
      *itsLog << LogIO::SEVERE << "No mapping for antenna " << ant1 << LogIO::EXCEPTION;
    }
    if (ant2 != 0 && antIdFromNo.find(ant2) == antIdFromNo.end()) {
      *itsLog << LogIO::SEVERE << "No mapping for antenna " << ant2 << LogIO::EXCEPTION;
    }

    // Check channel numbers; fail if there are inconsistencies.
    int chan1 = chans(inRow)(IPosition(1, 0));
    int chan2 = chans(inRow)(IPosition(1, 1));
    if (chan1 > chan2 || chan1 < -1 || chan2 < -1) {
      *itsLog << LogIO::SEVERE << "incorrect channel range " << chan1 << "-" << chan2
              << LogIO::EXCEPTION;
    }

    ms_p.flagCmd().addRow();
    outRow++;
    double time = (timerang(inRow)(IPosition(1, 0)) + timerang(inRow)(IPosition(1, 1))) / 2;
    double interval = timerang(inRow)(IPosition(1, 1)) - timerang(inRow)(IPosition(1, 0));
    msFlagCmd.time().put(outRow, time * C::day + rdate);
    msFlagCmd.interval().put(outRow, interval * C::day);
    msFlagCmd.type().put(outRow, "FLAG");
    msFlagCmd.reason().put(outRow, reason(inRow));
    msFlagCmd.level().put(outRow, 0);
    msFlagCmd.severity().put(outRow, severity(inRow));
    msFlagCmd.applied().put(outRow, 0);

    // Build command string
    ostringstream cmd;

    // antenna selection
    ant1 = (ant1 == 0) ? -1 : antIdFromNo[ant1];
    ant2 = (ant2 == 0) ? -1 : antIdFromNo[ant2];
    if (ant1 != -1) {
      cmd << "antenna='" << ant1;
      if (ant2 != -1) cmd << "&" << ant2;
      cmd << "'";
    }

    // field selection
    if (srcid(inRow) != 0) {
      if (cmd.str().size() > 0) cmd << " ";
      cmd << "field='" << srcid(inRow) - 1 << "'";
    }

    // spw selection
    ostringstream spw;
    Vector<int> bandsV;
    bool needSpw = false;
    int startFreqid = 0;
    int endFreqid = 0;
    if (fqid(inRow) > 0)
      startFreqid = endFreqid = fqid(inRow) - 1;
    else if (nFreqid_p > 0)
      endFreqid = nFreqid_p - 1;
    if (BANDSisScalar)
      bandsV = Vector<int>(1, bandsS(inRow));
    else
      bandsV = bands(inRow);
    for (int freqid = startFreqid; freqid <= endFreqid; freqid++) {
      for (int band = 0; band < bandsV.shape()(0); band++) {
        if (bandsV[band]) {
          if (spw.str().size() > 0) spw << ",";
          spw << (freqid * nIF) + band;
        } else {
          needSpw = true;
        }
      }
    }
    if (!needSpw) spw.str("*");
    if (needSpw || chan1 > 0) {
      if (cmd.str().size() > 0) cmd << " ";
      cmd << "spw='" << spw.str();
      if (chan1 > 0) {
        cmd << ":" << chan1 - 1 << "~" << chan2 - 1 << "'";
      }
      cmd << "'";
    }

    // correlation selection
    ostringstream corr;
    Vector<int> pflagsV = pflags(inRow);
    bool needCorr = false;
    for (int stk = 0; stk < noSTKD; stk++) {
      if (pflagsV[stk]) {
        if (corr.str().size()) corr << ",";
        corr << stokes[stk - firstSTK - 1];
      } else {
        needCorr = true;
      }
    }
    if (needCorr) {
      if (cmd.str().size() > 0) cmd << " ";
      cmd << "correlation='" << corr.str() << "'";
    }

    msFlagCmd.command().put(outRow, cmd.str());
  }

  return true;
}

bool FITSIDItoMS1::fillWeatherTable() {
  *itsLog << LogOrigin("FitsIDItoMS()", "fillWeatherTable");
  MSWeatherColumns& msWeather(msc_p->weather());

  int nVal = nrows();

  Table wxTab = oldfullTable("");
  ScalarColumn<double> time(wxTab, "TIME");
  ScalarColumn<float> timeint(wxTab, "TIME_INTERVAL");
  ScalarColumn<int> anNo(wxTab, "ANTENNA_NO");
  ScalarColumn<float> temperature(wxTab, "TEMPERATURE");
  ScalarColumn<float> pressure(wxTab, "PRESSURE");
  ScalarColumn<float> dewpoint(wxTab, "DEWPOINT");
  ScalarColumn<float> wind_velocity(wxTab, "WIND_VELOCITY");
  ScalarColumn<float> wind_direction(wxTab, "WIND_DIRECTION");
  ScalarColumn<float> wvr_h2o;
  if (weather_hasWater_p) wvr_h2o.attach(wxTab, "WVR_H2O");
  ScalarColumn<float> ionos_electron;
  if (weather_hasElectron_p) wvr_h2o.attach(wxTab, "IONOS_ELECTRON");

  int outRow = -1;
  for (int inRow = 0; inRow < nVal; inRow++) {
    ms_p.weather().addRow();
    outRow++;
    if (antIdFromNo.find(anNo(inRow)) != antIdFromNo.end()) {
      msWeather.antennaId().put(outRow, antIdFromNo[anNo(inRow)]);
    } else {
      *itsLog << LogIO::SEVERE << "Internal error: no mapping for ANTENNA_NO " << anNo(inRow)
              << LogIO::EXCEPTION;
    }
    msWeather.time().put(outRow, time(inRow) * C::day + rdate);
    msWeather.interval().put(outRow, timeint(inRow) * C::day);
    msWeather.dewPoint().put(outRow, dewpoint(inRow) + 273.15);
    msWeather.pressure().put(outRow, pressure(inRow));  // hPa == millibar
    msWeather.temperature().put(outRow, temperature(inRow) + 273.15);
    msWeather.windDirection().put(outRow, wind_direction(inRow) * M_PI / 180.0);
    msWeather.windSpeed().put(outRow, wind_velocity(inRow));
    if (weather_hasWater_p) msWeather.H2O().put(outRow, wvr_h2o(inRow));
    if (weather_hasElectron_p) msWeather.ionosElectron().put(outRow, wvr_h2o(inRow));
  }

  return true;
}

bool FITSIDItoMS1::handleGainCurve() {
  *itsLog << LogOrigin("FitsIDItoMS()", "handleGainCurve");

  ConstFitsKeywordList& kwl = kwlist();
  const FitsKeyword* fkw;
  std::string kwname;
  kwl.first();
  int nIF = 1;
  int nTabs = 1;
  while ((fkw = kwl.next())) {
    kwname = fkw->name();
    if (kwname == "NO_BAND") {
      nIF = fkw->asInt();
    }
    if (kwname == "NO_TABS") {
      nTabs = fkw->asInt();
    }
  }

  TableDesc td;
  std::string name = "GAIN_CURVE";

  td.comment() = "Gain curve table";
  td.addColumn(ScalarColumnDesc<int>("ANTENNA_ID", "Antenna identifier"));
  td.addColumn(ScalarColumnDesc<int>("FEED_ID", "Feed identifier"));
  td.addColumn(ScalarColumnDesc<int>("SPECTRAL_WINDOW_ID", "Spectral window identifier"));
  td.addColumn(ScalarColumnDesc<double>(
      "TIME", "Midpoint of time for which this set of parameters is accurate"));
  td.addColumn(ScalarColumnDesc<double>("INTERVAL",
                                        "Interval for which this set of parameters is accurate"));
  td.addColumn(ScalarColumnDesc<std::string>("TYPE", "Gain curve type"));
  td.addColumn(ScalarColumnDesc<int>("NUM_POLY", "Number of terms in polynomial"));
  td.addColumn(ArrayColumnDesc<float>("GAIN", "Gain polynomial"));
  td.addColumn(ArrayColumnDesc<float>("SENSITIVITY", "Antenna sensitivity"));
  TableMeasValueDesc measVal(td, "TIME");
  TableMeasDesc<MEpoch> measCol(measVal);
  measCol.write(td);
  TableQuantumDesc timeTqd(td, "TIME", Unit("s"));
  timeTqd.write(td);
  TableQuantumDesc intervalTqd(td, "INTERVAL", Unit("s"));
  intervalTqd.write(td);
  TableQuantumDesc sensTqd(td, "SENSITIVITY", Unit("K/Jy"));
  sensTqd.write(td);
  SetupNewTable tableSetup(ms_p.tableName() + "/" + name, td, Table::New);
  ms_p.rwKeywordSet().defineTable("GAIN_CURVE", Table(tableSetup));

  int nVal = nrows();
  bool dualPol = false;
  bool GCisScalar = false;

  Table gcTab = oldfullTable("");
  ScalarColumn<int> anNo(gcTab, "ANTENNA_NO");
  ScalarColumn<int> array(gcTab, "ARRAY");
  ScalarColumn<int> fqid(gcTab, "FREQID");
  ArrayColumn<int> type_1;
  ArrayColumn<int> nterm_1;
  ArrayColumn<int> xtyp_1;
  ArrayColumn<int> ytyp_1;
  ArrayColumn<float> gain_1;
  ArrayColumn<float> sens_1;
  ArrayColumn<int> type_2;
  ArrayColumn<int> nterm_2;
  ArrayColumn<int> xtyp_2;
  ArrayColumn<int> ytyp_2;
  ArrayColumn<float> gain_2;
  ArrayColumn<float> sens_2;
  ScalarColumn<int> type_1S;
  ScalarColumn<int> nterm_1S;
  ScalarColumn<int> xtyp_1S;
  ScalarColumn<int> ytyp_1S;
  ScalarColumn<float> gain_1S;
  ScalarColumn<float> sens_1S;
  ScalarColumn<int> type_2S;
  ScalarColumn<int> nterm_2S;
  ScalarColumn<int> xtyp_2S;
  ScalarColumn<int> ytyp_2S;
  ScalarColumn<float> gain_2S;
  ScalarColumn<float> sens_2S;
  int ytyp = 0, nterm = 0;
  try {
    type_1.attach(gcTab, "TYPE_1");
    nterm_1.attach(gcTab, "NTERM_1");
    xtyp_1.attach(gcTab, "X_TYP_1");
    ytyp_1.attach(gcTab, "Y_TYP_1");
    sens_1.attach(gcTab, "SENS_1");
    if (gcTab.tableDesc().isColumn("TYPE_2")) {
      type_2.attach(gcTab, "TYPE_2");
      nterm_2.attach(gcTab, "NTERM_2");
      xtyp_2.attach(gcTab, "X_TYP_2");
      ytyp_2.attach(gcTab, "Y_TYP_2");
      sens_2.attach(gcTab, "SENS_2");
      dualPol = true;
    }
  } catch (std::exception&) {
    type_1S.attach(gcTab, "TYPE_1");
    nterm_1S.attach(gcTab, "NTERM_1");
    xtyp_1S.attach(gcTab, "X_TYP_1");
    ytyp_1S.attach(gcTab, "Y_TYP_1");
    sens_1S.attach(gcTab, "SENS_1");
    if (gcTab.tableDesc().isColumn("TYPE_2")) {
      type_2S.attach(gcTab, "TYPE_2");
      nterm_2S.attach(gcTab, "NTERM_2");
      xtyp_2S.attach(gcTab, "X_TYP_2");
      ytyp_2S.attach(gcTab, "Y_TYP_2");
      sens_2S.attach(gcTab, "SENS_2");
      dualPol = true;
    }
    GCisScalar = true;
    if (nIF > 1) {
      *itsLog << LogIO::NORMAL << "Treating columns in input GAIN_CURVE table as scalar," << endl
              << " i.e. using same value for all bands." << LogIO::POST;
    }
  }
  if (GCisScalar && nTabs == 1) {
    gain_1S.attach(gcTab, "GAIN_1");
    if (gcTab.tableDesc().isColumn("GAIN_2")) gain_2S.attach(gcTab, "GAIN_2");
  } else {
    gain_1.attach(gcTab, "GAIN_1");
    if (gcTab.tableDesc().isColumn("GAIN_2")) gain_2.attach(gcTab, "GAIN_2");
  }

  Table msgc = ms_p.rwKeywordSet().asTable("GAIN_CURVE");
  Vector<float> sens(dualPol ? 2 : 1);

  int outRow = -1;
  for (int inRow = 0; inRow < nVal; inRow++) {
    for (int inIF = 0; inIF < nIF; inIF++) {
      msgc.addRow();
      outRow++;

      ScalarColumn<int> antennaIdCol(msgc, "ANTENNA_ID");
      ScalarColumn<int> feedIdCol(msgc, "FEED_ID");
      ScalarColumn<int> spwIdCol(msgc, "SPECTRAL_WINDOW_ID");
      ScalarColumn<double> timeCol(msgc, "TIME");
      ScalarColumn<double> intervalCol(msgc, "INTERVAL");
      ScalarColumn<std::string> typeCol(msgc, "TYPE");
      ScalarColumn<int> npolyCol(msgc, "NUM_POLY");
      ArrayColumn<float> gainCol(msgc, "GAIN");
      ArrayColumn<float> sensCol(msgc, "SENSITIVITY");

      IPosition thisIF = IPosition(1, inIF);
      if (GCisScalar && inIF == 0) {
        if (dualPol && (type_1S(inRow) != type_2S(inRow) || xtyp_1S(inRow) != xtyp_2S(inRow) ||
                        ytyp_1S(inRow) != ytyp_2S(inRow) || nterm_1S(inRow) != nterm_2S(inRow))) {
          *itsLog << "Distinct gain curve types per polarisation" << LogIO::POST;
          continue;
        }
        if (type_1S(inRow) != 2) {
          *itsLog << "Unsupported gain curve type " << type_1S(inRow) << LogIO::POST;
          continue;
        }
        ytyp = ytyp_1S(inRow);
        nterm = nterm_1S(inRow);
      } else if (!GCisScalar) {
        if (dualPol && (type_1(inRow)(thisIF) != type_2(inRow)(thisIF) ||
                        xtyp_1(inRow)(thisIF) != xtyp_2(inRow)(thisIF) ||
                        ytyp_1(inRow)(thisIF) != ytyp_2(inRow)(thisIF) ||
                        nterm_1(inRow)(thisIF) != nterm_2(inRow)(thisIF))) {
          *itsLog << "Distinct gain curve types per polarisation" << LogIO::POST;
          continue;
        }
        if (type_1(inRow)(thisIF) != 2) {
          *itsLog << "Unsupported gain curve type " << type_1(inRow)(thisIF) << LogIO::POST;
          continue;
        }
        ytyp = ytyp_1(inRow)(thisIF);
        nterm = nterm_1(inRow)(thisIF);
      }

      switch (ytyp) {
        case 1:
        case 2:
          break;
        default:
          *itsLog << "Unsupported gain curve coordinate type " << ytyp << LogIO::POST;
          continue;
      }

      if (antIdFromNo.find(anNo(inRow)) != antIdFromNo.end()) {
        antennaIdCol.put(outRow, antIdFromNo[anNo(inRow)]);
      } else {
        *itsLog << LogIO::SEVERE << "Internal error: no mapping for ANTENNA_NO " << anNo(inRow)
                << LogIO::EXCEPTION;
      }
      feedIdCol.put(outRow, -1);
      spwIdCol.put(outRow, inIF);
      switch (ytyp) {
        case 1:
          typeCol.put(outRow, "POWER(EL)");
          break;
        case 2:
          typeCol.put(outRow, "POWER(ZA)");
          break;
      }
      timeCol.put(outRow, (startTime_p + lastTime_p) / 2);
      intervalCol.put(outRow, lastTime_p - startTime_p);
      npolyCol.put(outRow, nterm);
      Matrix<float> gain(dualPol ? 2 : 1, nterm);
      if (GCisScalar && nTabs == 1) {
        gain.row(0) = gain_1S(inRow);
        if (dualPol) gain.row(1) = gain_2S(inRow);
      } else {
        gain.row(0) = gain_1(inRow)(Slice(inIF * nTabs, nterm));
        if (dualPol) gain.row(1) = gain_2(inRow)(Slice(inIF * nTabs, nterm));
      }
      gainCol.put(outRow, gain);
      if (GCisScalar) {
        sens(0) = sens_1S(inRow);
        if (dualPol) sens(1) = sens_2S(inRow);
      } else {
        sens(0) = sens_1(inRow)(thisIF);
        if (dualPol) sens(1) = sens_2(inRow)(thisIF);
      }
      sensCol.put(outRow, sens);
    }
  }

  ms_p.rwKeywordSet().asTable("GAIN_CURVE").flush();

  return true;
}

bool FITSIDItoMS1::handlePhaseCal() {
  *itsLog << LogOrigin("FitsIDItoMS()", "handlePhaseCal");

  ConstFitsKeywordList& kwl = kwlist();
  const FitsKeyword* fkw;
  std::string kwname;
  kwl.first();
  int nIF = 1;
  int nTones = 0;
  while ((fkw = kwl.next())) {
    kwname = fkw->name();
    if (kwname == "NO_BAND") {
      nIF = fkw->asInt();
    }
    if (kwname == "NO_TONES") {
      nTones = fkw->asInt();
    }
  }

  TableDesc td;
  std::string name = "PHASE_CAL";

  td.comment() = "Phase calibration table";
  td.addColumn(ScalarColumnDesc<int>("ANTENNA_ID", "Antenna identifier"));
  td.addColumn(ScalarColumnDesc<int>("FEED_ID", "Feed identifier"));
  td.addColumn(ScalarColumnDesc<int>("SPECTRAL_WINDOW_ID", "Spectral window identifier"));
  td.addColumn(ScalarColumnDesc<double>(
      "TIME", "Midpoint of time for which this set of parameters is accurate"));
  td.addColumn(ScalarColumnDesc<double>("INTERVAL",
                                        "Interval for which this set of parameters is accurate"));
  td.addColumn(ScalarColumnDesc<int>("NUM_TONES", "Number of phase-cal tones"));
  td.addColumn(ArrayColumnDesc<double>("TONE_FREQUENCY", "Phase-cal tone frequency"));
  td.addColumn(ArrayColumnDesc<Complex>("PHASE_CAL", "Phase-cal measurement"));
  td.addColumn(ScalarColumnDesc<double>("CABLE_CAL", "Cable calibration measurement"));
  TableMeasValueDesc measVal(td, "TIME");
  TableMeasDesc<MEpoch> measCol(measVal);
  measCol.write(td);
  TableQuantumDesc timeTqd(td, "TIME", Unit("s"));
  timeTqd.write(td);
  TableQuantumDesc intervalTqd(td, "INTERVAL", Unit("s"));
  intervalTqd.write(td);
  TableQuantumDesc toneFreqTqd(td, "TONE_FREQUENCY", Unit("Hz"));
  toneFreqTqd.write(td);
  TableQuantumDesc cableCalTqd(td, "CABLE_CAL", Unit("s"));
  cableCalTqd.write(td);
  SetupNewTable tableSetup(ms_p.tableName() + "/" + name, td, Table::New);
  ms_p.rwKeywordSet().defineTable("PHASE_CAL", Table(tableSetup));

  int nVal = nrows();
  bool dualPol = false;
  bool PCisScalar = false;

  Table pcTab = oldfullTable("");
  ScalarColumn<double> time(pcTab, "TIME");
  ScalarColumn<float> timeint(pcTab, "TIME_INTERVAL");
  ScalarColumn<int> anNo(pcTab, "ANTENNA_NO");
  ScalarColumn<int> array(pcTab, "ARRAY");
  ScalarColumn<int> fqid(pcTab, "FREQID");
  ScalarColumn<double> cable_cal(pcTab, "CABLE_CAL");
  ArrayColumn<double> pc_freq_1;
  ArrayColumn<float> pc_real_1;
  ArrayColumn<float> pc_imag_1;
  ArrayColumn<double> pc_freq_2;
  ArrayColumn<float> pc_real_2;
  ArrayColumn<float> pc_imag_2;
  ScalarColumn<double> pc_freq_1S;
  ScalarColumn<float> pc_real_1S;
  ScalarColumn<float> pc_imag_1S;
  ScalarColumn<double> pc_freq_2S;
  ScalarColumn<float> pc_real_2S;
  ScalarColumn<float> pc_imag_2S;
  try {
    pc_freq_1.attach(pcTab, "PC_FREQ_1");
    pc_real_1.attach(pcTab, "PC_REAL_1");
    pc_imag_1.attach(pcTab, "PC_IMAG_1");
    if (pcTab.tableDesc().isColumn("PC_FREQ_2")) {
      pc_freq_2.attach(pcTab, "PC_FREQ_2");  // this column is optional
      pc_real_2.attach(pcTab, "PC_REAL_2");  // this column is optional
      pc_imag_2.attach(pcTab, "PC_IMAG_2");  // this column is optional
      dualPol = true;
    }
  } catch (std::exception&) {
    pc_freq_1S.attach(pcTab, "PC_FREQ_1");
    pc_real_1S.attach(pcTab, "PC_REAL_1");
    pc_imag_1S.attach(pcTab, "PC_IMAG_1");
    if (pcTab.tableDesc().isColumn("PC_FREQ_2")) {
      pc_freq_2S.attach(pcTab, "PC_FREQ_2");  // this column is optional
      pc_real_2S.attach(pcTab, "PC_REAL_2");  // this column is optional
      pc_imag_2S.attach(pcTab, "PC_IMAG_2");  // this column is optional
      dualPol = true;
    }
    PCisScalar = true;
  }

  Table mspc = ms_p.rwKeywordSet().asTable("PHASE_CAL");

  int outRow = -1;
  for (int inRow = 0; inRow < nVal; inRow++) {
    for (int inIF = 0; inIF < nIF; inIF++) {
      mspc.addRow();
      outRow++;

      ScalarColumn<int> antennaIdCol(mspc, "ANTENNA_ID");
      ScalarColumn<int> feedIdCol(mspc, "FEED_ID");
      ScalarColumn<int> spwIdCol(mspc, "SPECTRAL_WINDOW_ID");
      ScalarColumn<double> timeCol(mspc, "TIME");
      ScalarColumn<double> intervalCol(mspc, "INTERVAL");
      ScalarColumn<int> ntonesCol(mspc, "NUM_TONES");
      ArrayColumn<double> freqCol(mspc, "TONE_FREQUENCY");
      ArrayColumn<Complex> phaseCalCol(mspc, "PHASE_CAL");
      ScalarColumn<double> cableCalCol(mspc, "CABLE_CAL");

      if (antIdFromNo.find(anNo(inRow)) != antIdFromNo.end()) {
        antennaIdCol.put(outRow, antIdFromNo[anNo(inRow)]);
      } else {
        *itsLog << LogIO::SEVERE << "Internal error: no mapping for ANTENNA_NO " << anNo(inRow)
                << LogIO::EXCEPTION;
      }
      feedIdCol.put(outRow, -1);
      spwIdCol.put(outRow, inIF);
      timeCol.put(outRow, time(inRow) * C::day + rdate);
      intervalCol.put(outRow, timeint(inRow) * C::day);
      ntonesCol.put(outRow, nTones);
      Matrix<double> freq(dualPol ? 2 : 1, nTones);
      if (PCisScalar) {
        freq.row(0) = pc_freq_1S(inRow);
        if (dualPol) freq.row(1) = pc_freq_2S(inRow);
      } else {
        freq.row(0) = pc_freq_1(inRow)(Slice(inIF * nTones, nTones));
        if (dualPol) freq.row(1) = pc_freq_2(inRow)(Slice(inIF * nTones, nTones));
      }
      freqCol.put(outRow, freq);
      Matrix<Complex> phase_cal(dualPol ? 2 : 1, nTones);
      if (PCisScalar) {
        phase_cal.row(0) = Complex(pc_real_1S(inRow), pc_imag_1S(inRow));
        if (dualPol) phase_cal.row(1) = Complex(pc_real_2S(inRow), pc_imag_2S(inRow));
      } else {
        for (int i = 0; i < nTones; i++) {
          IPosition thisTone = IPosition(1, inIF * nTones + i);
          phase_cal(0, i) = Complex(pc_real_1(inRow)(thisTone), pc_imag_1(inRow)(thisTone));
          if (dualPol)
            phase_cal(1, i) = Complex(pc_real_2(inRow)(thisTone), pc_imag_2(inRow)(thisTone));
        }
      }
      phaseCalCol.put(outRow, phase_cal);
      cableCalCol.put(outRow, cable_cal(inRow));
    }
  }

  ms_p.rwKeywordSet().asTable("PHASE_CAL").flush();

  return true;
}

bool FITSIDItoMS1::handleCalc() {
  *itsLog << LogOrigin("FitsIDItoMS()", "handleCalc");

  TableDesc td;
  std::string name = "EARTH_ORIENTATION";

  td.comment() = "Earth Orientation Parameters table";
  td.addColumn(
      ScalarColumnDesc<double>("TIME", "Time for which this set of parameters is accurate"));
  td.addColumn(ScalarColumnDesc<int>("OBSERVATION_ID", "Observation identifier"));
  td.addColumn(ScalarColumnDesc<double>("UT1_UTC", "UT1-UTC"));
  td.addColumn(ArrayColumnDesc<double>("PM", "Position of celestial pole"));
  td.addColumn(ScalarColumnDesc<std::string>("TYPE", "EOP type"));
  TableMeasValueDesc measVal(td, "TIME");
  TableMeasDesc<MEpoch> measCol(measVal);
  measCol.write(td);
  TableQuantumDesc timeTqd(td, "TIME", Unit("s"));
  timeTqd.write(td);
  TableQuantumDesc ut1utcTqd(td, "UT1_UTC", Unit("s"));
  ut1utcTqd.write(td);
  TableQuantumDesc pmTqd(td, "PM", Unit("rad"));
  pmTqd.write(td);
  SetupNewTable tableSetup(ms_p.tableName() + "/" + name, td, Table::New);
  ms_p.rwKeywordSet().defineTable("EARTH_ORIENTATION", Table(tableSetup));

  int nVal = nrows();

  Table eopTab = oldfullTable("");
  ScalarColumn<double> time(eopTab, "TIME");
  ScalarColumn<double> ut1utc(eopTab, "UT1-UTC");
  ArrayColumn<double> wobxy(eopTab, "WOBXY");
  ScalarColumn<std::string> ut1type(eopTab, "UT1 TYPE");
  ScalarColumn<std::string> wobtype(eopTab, "WOB TYPE");

  Table mseop = ms_p.rwKeywordSet().asTable("EARTH_ORIENTATION");

  int outRow = -1;
  for (int inRow = 0; inRow < nVal; inRow++) {
    mseop.addRow();
    outRow++;

    ScalarColumn<double> timeCol(mseop, "TIME");
    ScalarColumn<int> obsIdCol(mseop, "OBSERVATION_ID");
    ScalarColumn<double> ut1utcCol(mseop, "UT1_UTC");
    ArrayColumn<double> pmCol(mseop, "PM");
    ScalarColumn<std::string> typeCol(mseop, "TYPE");

    timeCol.put(outRow, time(inRow) * C::day + rdate);
    obsIdCol.put(outRow, 0);
    ut1utcCol.put(outRow, ut1utc(inRow));
    pmCol.put(outRow, wobxy(inRow) * C::arcsec);
    if (ut1type(inRow) == "E" || wobtype(inRow) == "E")
      typeCol.put(outRow, "PREDICTED");
    else if (ut1type(inRow) == "P" || wobtype(inRow) == "P")
      typeCol.put(outRow, "PRELIMINARY");
    else if (ut1type(inRow) == "F" || wobtype(inRow) == "F")
      typeCol.put(outRow, "FINAL");
  }

  ms_p.rwKeywordSet().asTable("EARTH_ORIENTATION").flush();

  return true;
}

bool FITSIDItoMS1::handleModelComps() {
  *itsLog << LogOrigin("FitsIDItoMS()", "handleModelComps");

  ConstFitsKeywordList& kwl = kwlist();
  const FitsKeyword* fkw;
  std::string kwname;
  kwl.first();
  int fftTwid = 0;
  std::string taperFn;
  while ((fkw = kwl.next())) {
    kwname = fkw->name();
    if (kwname == "FFT_TWID") {
      fftTwid = fkw->asInt();
    }
    if (kwname == "TAPER_FN") {
      taperFn = fkw->asString();
      TrimInPlace(taperFn);
    }
  }

  if (array_p == "VLBA" && fftTwid != 1) {
    *itsLog << LogIO::SEVERE << "Data needs FFT artifact corrections; this is not yet implemented."
            << LogIO::POST;
  }
  if (array_p == "VLBA" && taperFn != "UNIFORM") {
    *itsLog << LogIO::SEVERE << "Data was correlated with " << taperFn
            << " taper; support for this taper is not yet implemented." << LogIO::POST;
  }

  // make the content of the MODEL_COMPS table available in the MS (t.b.d.)
  Table mcTab = oldfullTable("");

  return true;
}

void FITSIDItoMS1::fixEpochReferences() {
  *itsLog << LogOrigin("FitsIDItoMS()", "fixEpochReferences");
  if (timsys_p == "IAT") timsys_p = "TAI";
  if (timsys_p == "UTC" || timsys_p == "TAI") {
    if (timsys_p == "UTC") msc_p->setEpochRef(MEpoch::UTC, false);
    if (timsys_p == "TAI") msc_p->setEpochRef(MEpoch::TAI, false);
  } else {
    if (timsys_p != "")
      *itsLog << LogIO::SEVERE << "Unhandled time reference frame: " << timsys_p << LogIO::POST;
  }
}

void FITSIDItoMS1::updateTables(const std::string& MStmpDir) {
  const Vector<double> obsTime = msc_p->observation().timeRange()(0);
  // update polarization table
  // this should be a polarization table in _tmp directory
  // This is expected to call after getAxisInfo.
  std::string MSFileName;
  MSFileName = MStmpDir + "/FREQUENCY";
  MeasurementSet mssub(MSFileName, Table::Update);
  ms_p = mssub;
  msc_p = new MSColumns(ms_p);
  MSPolarizationColumns& msPol(msc_p->polarization());
  msPol.corrType().put(0, corrType_p);
  msPol.corrProduct().put(0, corrProduct_p);
  delete msc_p;

  // update time in the field table
  MSFileName = MStmpDir + "/SOURCE";
  MeasurementSet mssub2(MSFileName, Table::Update);
  ms_p = mssub2;
  msc_p = new MSColumns(ms_p);
  int nrow = ms_p.field().nrow();
  MSFieldColumns& msFld(msc_p->field());

  for (int row = 0; row < nrow; row++) {
    msFld.time().put(row, obsTime(0));
    //    cout << "update: obsTime=" << obsTime(0) << endl;
  }

  delete msc_p;

  // update time in the feed table
  MSFileName = MStmpDir + "/ANTENNA";
  MeasurementSet mssub3(MSFileName, Table::Update);
  ms_p = mssub3;
  msc_p = new MSColumns(ms_p);
  nrow = ms_p.feed().nrow();
  MSFeedColumns& msFeed(msc_p->feed());

  for (int row = 0; row < nrow; row++) {
    // cout << "update: feed time =" << msFeed.time()(row) << ", rdate " << rdate  << endl;
    msFeed.time().put(row, msFeed.time()(row) + rdate);  // add the reference date
    // cout << "update: feed time new =" << msFeed.time()(row)  << endl;
  }

  delete msc_p;

  msc_p = nullptr;
}

bool FITSIDItoMS1::readFitsFile(const std::string& msFile) {
  *itsLog << LogOrigin("FitsIDItoMS()", "readFitsFile");

  int nField = 0, nSpW = 0;

  std::string tmpPolTab;

  std::string extname(FITSIDItoMS1::extname());
  RTrimInPlace(extname, ' ');

  *itsLog << LogIO::NORMAL << "Found binary table " << extname << LogIO::POST;

  if (extname == "UV_DATA") {
    std::string tmpdir = msFile + "_tmp";
    getAxisInfo();

    if (firstMain) {
      bool useTSM = true;
      bool mainTbl = true;

      setupMeasurementSet(msFile, useTSM, mainTbl);

      fillMSMainTable(msFile, nField, nSpW);
      fillObsTables();

      fixEpochReferences();

      updateTables(tmpdir);

      firstMain = false;
    } else {
      fillMSMainTable(msFile, nField, nSpW);
      fillObsTables();
    }
  }

  else {
    bool useTSM = false;
    bool mainTbl = false;
    bool addCorrMode = false;
    bool addSyscal = false;
    bool addWeather = false;
    bool addGainCurve = false;
    bool addPhaseCal = false;
    bool addEOP = false;

    if (firstSyscal && extname == "SYSTEM_TEMPERATURE") {
      addSyscal = true;
      firstSyscal = false;
    }

    if (firstWeather && extname == "WEATHER") {
      addWeather = true;
      firstWeather = false;
    }

    if (firstGainCurve && extname == "GAIN_CURVE") {
      addGainCurve = true;
      firstGainCurve = false;
    }

    if (firstPhaseCal && extname == "PHASE-CAL") {
      addPhaseCal = true;
      firstPhaseCal = false;
    }

    if (firstPhaseCal && extname == "CALC") {
      addEOP = true;
      firstEOP = false;
    }

    setupMeasurementSet(msFile, useTSM, mainTbl, addCorrMode, addSyscal, addWeather, addGainCurve,
                        addPhaseCal, addEOP);

    bool success = true;  // for the optional tables, we have a return value permitting us
                          // to skip them if they cannot be read

    if (extname == "ARRAY_GEOMETRY")
      fillAntennaTable();
    else if (extname == "SOURCE")
      fillFieldTable();
    else if (extname == "FREQUENCY")
      fillSpectralWindowTable();
    else if (extname == "ANTENNA")
      fillFeedTable();
    else if (extname == "INTERFEROMETER_MODEL")
      success = fillCorrelatorModelTable();
    else if (extname == "SYSTEM_TEMPERATURE")
      success = fillSysCalTable();
    else if (extname == "FLAG")
      success = fillFlagCmdTable();
    else if (extname == "GAIN_CURVE")
      success = handleGainCurve();
    else if (extname == "PHASE-CAL")
      success = handlePhaseCal();
    else if (extname == "WEATHER")
      success = fillWeatherTable();
    else if (extname == "MODEL_COMPS")
      success = handleModelComps();
    else if (extname == "CALC")
      success = handleCalc();
    else if (extname == "BASELINE" || extname == "BANDPASS" || extname == "CALIBRATION") {
      *itsLog << LogIO::WARN << "FITS-IDI table " << extname
              << " not yet supported. Will ignore it." << LogIO::POST;
      return false;
    } else {
      if (extname != "TAPE_STATISTICS" && nrows() > 0) {
        *itsLog << LogIO::WARN << "Extension " << extname
                << " not part of the FITS-IDI convention. Will ignore it." << LogIO::POST;
      }
      return false;
    }
    if (!success) {
      *itsLog << LogIO::WARN << "The optional FITS-IDI table " << extname
              << " could not be read. Will ignore it." << LogIO::POST;
      return false;
    }
  }

  return true;
}

}  // namespace casacore
