// # measuresdata.cc: Program to read IERS and other data for Measure conversion
// # Copyright (C) 2007-2008,2011,2013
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

// # Includes
#include <casacore/tables/Tables/SetupNewTab.h>
#include <casacore/tables/Tables/Table.h>
#include <casacore/tables/Tables/TableDesc.h>
#include <casacore/tables/Tables/TableInfo.h>
#include <casacore/tables/Tables/ArrayColumn.h>
#include <casacore/tables/Tables/ScaColDesc.h>
#include <casacore/tables/Tables/ScalarColumn.h>
#include <casacore/tables/Tables/ArrColDesc.h>
#include <casacore/tables/Tables/BaseColDesc.h>
#include <casacore/tables/Tables/TableRecord.h>
#include <casacore/casa/Arrays/Vector.h>
#include <casacore/casa/BasicMath/Math.h>
#include <casacore/casa/BasicSL/String.h>
#include <casacore/casa/Exceptions/Error.h>
#include <casacore/casa/Inputs/Input.h>
#include <casacore/casa/Inputs/Param.h>
#include <casacore/casa/OS/Path.h>
#include <casacore/casa/OS/File.h>
#include <casacore/casa/OS/RegularFile.h>
#include <casacore/casa/Quanta/MVTime.h>
#include <casacore/casa/Quanta/Quantum.h>
#include <casacore/casa/Utilities/Assert.h>
#include <casacore/casa/Utilities/Regex.h>
#include <casacore/casa/fstream.h>
#include <casacore/casa/iomanip.h>
#include <casacore/casa/iostream.h>
#include <casacore/casa/sstream.h>
#include <casacore/casa/stdio.h>
#include <map>
#include <vector>
#include <algorithm>
#include <string>

#include <casacore/casa/namespace.h>

// Version
const std::string PROG_VS = "20110502wnb";

// Using
using std::map;
using std::vector;

//*************************************************************************//
// Description
//*************************************************************************//

// <synopsis>
// The measuresdata program is able to analyse ascii tables
// (or sinex files or xml files) and convert them into casa Tables which
// can be used by e.g. the Measures class.
//
// The files have to be obtained by other means (e.g. a python script,
// manually or another script (e.g. the provided measuresdata-update script.
//
// Normal operation:
// <li>
// <item> call the program measuresdata. The program can have arguments (see
// later, but the defaults suffice. The program will produce a cout log.
// <item> the program will return with either a failure status or with
// success status. In latter case a resource file (measuresdata.rc) will
// be present. This file will have format:
// <li>
// <item> status: [end|cont]
// <item> ftp: <node-address>
// <item> dir: <ftp-directory>
// <item> file: <ftp-file>
// <item> data: ascii
// <item> arg: <arguments to call back to measuresdata
// </li>
// if the status is given as 'end' the program is finished; if it is given as
// 'cont' the script should obtain the file given by ftp, dir and file and
// call measuresdata back with all the info in arg.
// <item> loop with calls to measuresdata
// </li>
// The arguments to measuresdata are given in casa 'Inputs' format. I.e.
// as 'key=value'. In the following the key is followed by default.
// <li>
// <item> type[all] [ALL|IERS|JPL|TAI_UTC|....] : type(s) of tables to produce
// <item> in[-] [<file-name to process> | -] : input ascii file.
// Normally determined by measuresdata program
// <item> refresh[n] [y|n] : force a table refresh within the minimum
// refresh period
// <item> renew[n] [y|n] : force a table renew, rather than an update, if
// table has to be refreshed.
// <item> derange[1960,now+20] [yyyy,yyyy] : the wanted range for the JPL
// planetary tables.
// <item> dir[./] <base directory for tables>
// </li>
// </synopsis>

//*************************************************************************//
// Declarations
//*************************************************************************//

// Structures
struct tableProperties;
struct inputValues;
struct columnDescr;
struct formatDescr;

// Routines
int last_mjd(const Table *tab);
double today_mjd();
double today_now();
double double_data(const std::string &in);
std::string date_string(double date);
std::string version_string(double vs, unsigned int w = 9, unsigned int p = 4);
double vsdate_mjd(const Table *tab);
std::string get_version(const Table *tab);
double dget_version(const Table *tab);
double dget_tversion(const Table *tab);
void put_version(Table *tab, double vs);
void put_vsdate(Table *tab);
int int_data(const std::string &in);
bool split_data(vector<std::string> &out, const std::string &in, const Regex &pat = RXwhite);
Table *openr_table(const std::string &tnam);
bool close_table(const std::string &tnam, Table *&tab, double vsup = 0, bool timup = true,
                 bool timshow = true);
bool IERSeop(tableProperties &tprop, inputValues &inVal);
bool IERSpred(tableProperties &tprop, inputValues &inVal);
bool JPLDE(tableProperties &tprop, inputValues &inVal);
bool TAI_UTC(tableProperties &tprop, inputValues &inVal);
bool IERSeop97(tableProperties &tprop, inputValues &inVal);
bool IERSeop2000(tableProperties &tprop, inputValues &inVal);
bool IERSpredict(tableProperties &tprop, inputValues &inVal);
bool IERSpredict2000(tableProperties &tprop, inputValues &inVal);
bool IGRF(tableProperties &tprop, inputValues &inVal);
bool DE200(tableProperties &tprop, inputValues &inVal);
bool DE405(tableProperties &tprop, inputValues &inVal);

//*************************************************************************//
// Data structures and constants
//*************************************************************************//

// Inputs description
struct inputValues {
  // Data derived from argv inputs
  std::string appVersion;  // Program version
  std::string type;        // Table type (e.g. TAI_UTC)
  std::string dir;         // Table data base directory (e.g. /aips++/data)
  std::string in;          // Input file name (e.g. ./tai.in)
  bool refresh;            // Refresh, even if not necesaary for this file
  bool renew;              // Force renew complete table, rather than an update
  Block<int> derange;      // Range of DE table years.
  std::string ofile;       // Name of output link file
  unsigned int x__n;       // Current pointer in list of processes
  bool x__rep;             // Repeating
  bool x__fn;              // Should be a filename given
  vector<double> x__val;   // Parameter values
  // Derived data
  bool testOnly;              // Test if to be updated/renewed
  vector<std::string> types;  // List of all types to do (e.g. TAI_UTC IERSeop97)
  std::string intype;         // Given intype (e.g. al)
  std::string fulltype;       // Given proper input type (e.g. ALL)
  double lastmjd;             // Current last mjd
  bool noup;                  // Skip update
  bool forcedel;              // Force delete
  bool end;                   // End of cyle
};

// Default inputs
const inputValues defVal = {
    PROG_VS,            // Program version
    "all",              // Table type
    ".",                // Table base directory
    "-",                // Name of input file (or - if unknown)
    false,              // Force refresh
    false,              // Force renew
    Block<int>(2),      // DE table range
    "measuresdata.rc",  // Output rc file
    0,                  // Current pointer in list of processes
    false,              // Repeating
    false,              // Should be a filename given
    vector<double>(),   // Parameter values
    // Derived
    true,                   // Test if to be updated/renewed
    vector<std::string>(),  // All types to do
    "",                     // Given type in input
    "",                     // Full input type name
    0.0,                    // Current last mjd
    false,                  // Skip update
    false,                  // Force delete
    true                    // End of cycle
};

// Current inputs
inputValues inVal;

//*************************************************************************//

// Format descriptor
struct formatDescr {
  // Format types
  enum FormTypes {
    X,           // Skip
    A,           // ASCII
    I,           // Int
    F,           // Float
    N_FormTypes  // Number of formats
  };
  FormTypes form;  // Format
  size_t start;    // Start address in string
  size_t n;        // Number in sub-string
};

// IERSpredict
const std::string IERSpredictFormat = std::string("") + "i2 i2 i2 x f8 x a1 x f9 f9 x f9 f9 x2 " +
                                      "a1 f10 f10 x f7 f7 x2 a1 x f9 f9 x f9 f9 X51";

// IERSpredict2000
const std::string &IERSpredict2000Format = IERSpredictFormat;

// IGRF
const std::string IGRFFormat =
    std::string("") + "a1 i3 i3 f7 f7 f7 f7 f7 f7 f7 f7 f7 f7 f7" +
    " f7 f7 f7 f7 f7 f7 f7 f7 f7 f9 f10 f10 f9 f8";  // 24 coefficients and SV

//*************************************************************************//

// Column descriptor
struct columnDescr {
  // Column types
  enum ColTypes {
    CTD,        // Double
    CTI,        // Int
    CTS,        // String
    CTAD,       // Double array
    N_ColTypes  // Number of types
  };
  std::string colName;  // Name of column
  std::string unit;     // Units in column
  ColTypes colType;     // Column type
  unsigned int colId;   // Number input column
};

// TAI_UTC
const columnDescr TAI_UTCCol[] = {{"MJD", "d", columnDescr::CTD, 4},
                                  {"dUTC", "s", columnDescr::CTD, 6},
                                  {"Offset", "d", columnDescr::CTD, 11},
                                  {"Multiplier", "s", columnDescr::CTD, 13},
                                  {"", "", columnDescr::N_ColTypes, 0}};

// IERSeop97
const columnDescr IERSeop97Col[] = {
    {"MJD", "d", columnDescr::CTD, 4},         {"x", "arcsec", columnDescr::CTD, 5},
    {"Dx", "arcsec", columnDescr::CTD, 13},    {"y", "arcsec", columnDescr::CTD, 6},
    {"Dy", "arcsec", columnDescr::CTD, 14},    {"dUT1", "s", columnDescr::CTD, 7},
    {"DdUT1", "s", columnDescr::CTD, 15},      {"LOD", "s", columnDescr::CTD, 12},
    {"DLOD", "s", columnDescr::CTD, 20},       {"dPsi", "arcsec", columnDescr::CTD, 8},
    {"DdPsi", "arcsec", columnDescr::CTD, 16}, {"dEps", "arcsec", columnDescr::CTD, 9},
    {"DdEps", "arcsec", columnDescr::CTD, 17}, {"", "", columnDescr::N_ColTypes, 0}};

// IERSeop2000
const columnDescr IERSeop2000Col[] = {
    {"MJD", "d", columnDescr::CTD, 3},       {"x", "arcsec", columnDescr::CTD, 4},
    {"Dx", "arcsec", columnDescr::CTD, 10},  {"y", "arcsec", columnDescr::CTD, 5},
    {"Dy", "arcsec", columnDescr::CTD, 11},  {"dUT1", "s", columnDescr::CTD, 6},
    {"DdUT1", "s", columnDescr::CTD, 12},    {"LOD", "s", columnDescr::CTD, 7},
    {"DLOD", "s", columnDescr::CTD, 13},     {"dX", "arcsec", columnDescr::CTD, 8},
    {"DdX", "arcsec", columnDescr::CTD, 14}, {"dY", "arcsec", columnDescr::CTD, 9},
    {"DdY", "arcsec", columnDescr::CTD, 15}, {"", "", columnDescr::N_ColTypes, 0}};

// IERSpredict
const columnDescr IERSpredictCol[] = {
    {"MJD", "d", columnDescr::CTD, 3},         {"x", "arcsec", columnDescr::CTD, 5},
    {"Dx", "arcsec", columnDescr::CTD, 6},     {"y", "arcsec", columnDescr::CTD, 7},
    {"Dy", "arcsec", columnDescr::CTD, 8},     {"dUT1", "s", columnDescr::CTD, 10},
    {"DdUT1", "s", columnDescr::CTD, 11},      {"LOD", "s", columnDescr::CTD, 12},
    {"DLOD", "s", columnDescr::CTD, 13},       {"dPsi", "arcsec", columnDescr::CTD, 15},
    {"DdPsi", "arcsec", columnDescr::CTD, 16}, {"dEps", "arcsec", columnDescr::CTD, 17},
    {"DdEps", "arcsec", columnDescr::CTD, 18}, {"", "", columnDescr::N_ColTypes, 0}};

// IERSpredict2000
const columnDescr IERSpredict2000Col[] = {
    {"MJD", "d", columnDescr::CTD, 3},       {"x", "arcsec", columnDescr::CTD, 5},
    {"Dx", "arcsec", columnDescr::CTD, 6},   {"y", "arcsec", columnDescr::CTD, 7},
    {"Dy", "arcsec", columnDescr::CTD, 8},   {"dUT1", "s", columnDescr::CTD, 10},
    {"DdUT1", "s", columnDescr::CTD, 11},    {"LOD", "s", columnDescr::CTD, 12},
    {"DLOD", "s", columnDescr::CTD, 13},     {"dX", "arcsec", columnDescr::CTD, 15},
    {"DdX", "arcsec", columnDescr::CTD, 16}, {"dY", "arcsec", columnDescr::CTD, 17},
    {"DdY", "arcsec", columnDescr::CTD, 18}, {"", "", columnDescr::N_ColTypes, 0}};

// IGRF
const columnDescr IGRFCol[] = {{"MJD", "d", columnDescr::CTD, 0},
                               {"COEF", "nT/km", columnDescr::CTAD, 0},
                               {"dCOEF", "nT/km/a", columnDescr::CTAD, 0},
                               {"", "", columnDescr::N_ColTypes, 0}};

// DE200
const columnDescr DE200Col[] = {{"MJD", "d", columnDescr::CTD, 0},
                                {"x", "", columnDescr::CTAD, 0},
                                {"", "", columnDescr::N_ColTypes, 0}};

// DE405
const columnDescr DE405Col[] = {{"MJD", "d", columnDescr::CTD, 0},
                                {"x", "", columnDescr::CTAD, 0},
                                {"", "", columnDescr::N_ColTypes, 0}};

//*************************************************************************//

// Table properties
struct tableProperties {
  std::string type;       // Table type (e.g. TAI_UTC)
  double version;         // Double version of table
  double updper;          // Minimum update period in days
  bool renew;             // Always renew, not update this table (normally false)
  double MJD0;            // Start MJD of table
  double dMJD;            // Increment MJD in table
  std::string tnam;       // Table name (e.g. geodetic/TAI_UTC)
  std::string connectAs;  // Connection protocol (ftp or html)
  std::string protoc;     // Data protocol (ascii)
  bool (*rout)(tableProperties &, inputValues &);  // Routine to call
  const columnDescr *cdesc;                        // Column descriptions
  TableDesc *td;                                   // Table descriptor
  vector<std::string> colnames;                    // Column names
  vector<unsigned int> colids;                     // Input column id
  vector<TableColumn *> columns;                   // Table columns for access
  std::string title;                               // Long title
  std::string contents;                            // Contents indicator; e.g. leapSecond
  bool repeat;                                     // More than one input possible
  std::string info;                                // Information fields space separated
  vector<std::string> vinfo;                       // Information fields
  const std::string *formatString;                 // Format string
  vector<formatDescr> fdesc;                       // Input format descriptions
  std::string fileAddress[3];  // Remote file address (node, directory, file name)
};

// Types that can be specified
const std::string intypes[][2] = {{"ALL", "IERS IGRF JPL"},
                                  {"IERS", "TAI_UTC EOP Predict"},
                                  {"EOP", "IERSeop97 IERSeop2000"},
                                  {"Predict", "IERSpredict IERSpredict2000"},
                                  {"JPL", "DE200 DE405"},
                                  {"TAI_UTC", "TAI_UTC"},
                                  {"IERSeop97", "IERSeop97"},
                                  {"IERSeop2000", "IERSeop2000"},
                                  {"IERSpredict", "IERSpredict"},
                                  {"IERSpredict2000", "IERSpredict2000"},
                                  {"IGRF", "IGRF"},
                                  {"DE200", "DE200"},
                                  {"DE405", "DE405"},
                                  {"", ""}};

const tableProperties allProperties[] = {
    // Type			Version			Update period
    // Always renew		MJD0			dMJD
    // Table name			Connection protocol	Data protocol
    // Routine			Columns			Table descriptor
    // Column names		Column ids		Columns
    // Title						Contents
    // Repeat			Info			Vector info
    // Format string		Input format descriptions
    // File address

    {"TAI_UTC",
     1.0,
     31.0,
     true,
     37300,
     0.0,
     "geodetic/TAI_UTC",
     "https",
     "ascii",
     &TAI_UTC,
     TAI_UTCCol,
     nullptr,
     vector<std::string>(),
     vector<unsigned int>(),
     vector<TableColumn *>(),
     "TAI_UTC difference obtained from USNO",
     "leapSecond",
     false,
     "",
     vector<std::string>(),
     nullptr,
     vector<formatDescr>(),
     {"maia.usno.navy.mil", "ser7", "tai-utc.dat"}},

    //**********************************************************************//

    {"IERSeop97",
     2.0,
     34.0,
     false,
     37664,
     1.0,
     "geodetic/IERSeop97",
     "ftp",
     "ascii",
     &IERSeop97,
     IERSeop97Col,
     nullptr,
     vector<std::string>(),
     vector<unsigned int>(),
     vector<TableColumn *>(),
     "IERS EOPC04_20 Earth Orientation Data from IERS",
     "eop97",
     true,
     "",
     vector<std::string>(),
     nullptr,
     vector<formatDescr>(),
     {"hpiers.obspm.fr", "iers/eop/eopc04", "eopc04.dPsi_dEps.IAU1980.1962-now"}},

    //**********************************************************************//

    {"IERSeop2000",
     2.0,
     34.0,
     false,
     37664,
     1.0,
     "geodetic/IERSeop2000",
     "ftp",
     "ascii",
     &IERSeop2000,
     IERSeop2000Col,
     nullptr,
     vector<std::string>(),
     vector<unsigned int>(),
     vector<TableColumn *>(),
     "IERS EOP2000C04_20 Earth Orientation Data IAU2000",
     "eop2000",
     true,
     "",
     vector<std::string>(),
     nullptr,
     vector<formatDescr>(),
     {"hpiers.obspm.fr", "iers/eop/eopc04", "eopc04_IAU2000.62-now"}},

    //**********************************************************************//

    {"IERSpredict",
     2.0,
     3.0,
     false,
     0.0,
     1.0,
     "geodetic/IERSpredict",
     "https",
     "ascii",
     &IERSpredict,
     IERSpredictCol,
     nullptr,
     vector<std::string>(),
     vector<unsigned int>(),
     vector<TableColumn *>(),
     "IERS Earth Orientation Data predicted from NEOS",
     "predict",
     false,
     "",
     vector<std::string>(),
     &IERSpredictFormat,
     vector<formatDescr>(),
     {"maia.usno.navy.mil", "ser7", "finals.daily"}},

    //**********************************************************************//

    {"IERSpredict2000",
     2.0,
     3.0,
     false,
     0.0,
     1.0,
     "geodetic/IERSpredict2000",
     "https",
     "ascii",
     &IERSpredict2000,
     IERSpredict2000Col,
     nullptr,
     vector<std::string>(),
     vector<unsigned int>(),
     vector<TableColumn *>(),
     "IERS EOP2000C04_05 Earth Orientation Data IAU2000",
     "predict2000",
     false,
     "",
     vector<std::string>(),
     &IERSpredict2000Format,
     vector<formatDescr>(),
     {"maia.usno.navy.mil", "ser7", "finals2000A.daily"}},

    //**********************************************************************//

    {"IGRF",
     2.0,
     0.0,
     true,
     13193.75,
     1826.25,
     "geodetic/IGRF",
     "http",
     "ascii",
     &IGRF,
     IGRFCol,
     nullptr,
     vector<std::string>(),
     vector<unsigned int>(),
     vector<TableColumn *>(),
     "IGRF12 reference magnetic field",
     "earthField",
     false,
     "",
     vector<std::string>(),
     &IGRFFormat,
     vector<formatDescr>(),
     {"www.ngdc.noaa.gov", "IAGA/vmod/coeffs", "igrf12coeffs.txt"}},

    //**********************************************************************//

    {"DE200",
     2.0,
     0.0,
     false,
     0.0,
     0.0,
     "ephemerides/DE200",
     "ftp",
     "ascii",
     &DE200,
     DE200Col,
     nullptr,
     vector<std::string>(),
     vector<unsigned int>(),
     vector<TableColumn *>(),
     "JPL Planetary ephemeris DE200",
     "DE200",
     true,
     "header.200 ascp****.200",
     vector<std::string>(),
     nullptr,
     vector<formatDescr>(),
     {"ssd.jpl.nasa.gov", "pub/eph/planets/ascii/de200", ""}},

    //**********************************************************************//

    {"DE405",
     2.0,
     0.0,
     false,
     0.0,
     0.0,
     "ephemerides/DE405",
     "ftp",
     "ascii",
     &DE405,
     DE405Col,
     nullptr,
     vector<std::string>(),
     vector<unsigned int>(),
     vector<TableColumn *>(),
     "JPL Planetary ephemeris DE405",
     "DE405",
     true,
     "header.405 ascp****.405",
     vector<std::string>(),
     nullptr,
     vector<formatDescr>(),
     {"ssd.jpl.nasa.gov", "pub/eph/planets/ascii/de405", ""}},

    //**********************************************************************//

    {"",
     0.0,
     0.0,
     false,
     0.0,
     0.0,
     "",
     "",
     "",
     nullptr,
     DE405Col,
     nullptr,
     vector<std::string>(),
     vector<unsigned int>(),
     vector<TableColumn *>(),
     "",
     "",
     true,
     "",
     vector<std::string>(),
     nullptr,
     vector<formatDescr>(),
     {"", "", ""}}  // last table
};

// As vectors/maps
// All input types
vector<std::string> types;
// Expansion per input type
map<std::string, vector<std::string>> multypes;
// Properties
map<std::string, tableProperties> properties;

// Check existence of and fill properties
void fillProperty(vector<std::string> &field, const std::string &in) {
  for (unsigned int i = 0;; ++i) {  // Check if properties exist
    if (allProperties[i].type.empty()) break;
    if (allProperties[i].type == in) {
      properties[in] = allProperties[i];
      field.push_back(in);
    };
  };
}

// Expand multiple fields and fill properties and types
void expandTypes(vector<std::string> &field, const std::string &in) {
  vector<std::string> tmp;
  for (unsigned int i = 0;; ++i) {
    if (intypes[i][0].empty()) break;
    if (intypes[i][0] == in && !split_data(tmp, intypes[i][1])) tmp.resize(0);
  };
  if ((!tmp.empty() && tmp.size() == 1 && tmp[0] == in) || tmp.empty())
    fillProperty(field, in);
  else
    for (unsigned int j = 0; j < tmp.size(); ++j) expandTypes(field, tmp[j]);
}

// Create type related lists and maps
void makeMaps() {
  // Multiple types
  for (unsigned int i = 0;; ++i) {
    vector<std::string> field;
    if (intypes[i][0].empty()) break;
    types.push_back(intypes[i][0]);
    expandTypes(field, intypes[i][0]);
    if (!field.empty()) multypes[intypes[i][0]] = field;
  };
}

// Create table properties
void makeProperties() {
  // Create Table descriptor
  for (unsigned int i = 0;; ++i) {
    if (allProperties[i].type.empty()) break;
    properties[allProperties[i].type].td = new TableDesc(allProperties[i].type, TableDesc::Scratch);
    for (unsigned int j = 0;; ++j) {
      if (allProperties[i].cdesc[j].colName.empty()) break;
      properties[allProperties[i].type].colnames.push_back(allProperties[i].cdesc[j].colName);
      properties[allProperties[i].type].colids.push_back(allProperties[i].cdesc[j].colId);
      BaseColumnDesc *tcd = nullptr;
      switch (allProperties[i].cdesc[j].colType) {
        case columnDescr::CTD:
          tcd = new ScalarColumnDesc<double>(allProperties[i].cdesc[j].colName, "",
                                             "IncrementalStMan", "IncrementalStMan");
          if (!allProperties[i].cdesc[j].unit.empty()) {
            tcd->rwKeywordSet().define("UNIT", allProperties[i].cdesc[j].unit);
          };
          break;
        case columnDescr::CTI:
          tcd = new ScalarColumnDesc<int>(allProperties[i].cdesc[j].colName, "", "IncrementalStMan",
                                          "IncrementalStMan");
          if (!allProperties[i].cdesc[j].unit.empty()) {
            tcd->rwKeywordSet().define("UNIT", allProperties[i].cdesc[j].unit);
          };
          break;
        case columnDescr::CTS:
          tcd = new ScalarColumnDesc<std::string>(allProperties[i].cdesc[j].colName, "",
                                                  "IncrementalStMan", "IncrementalStMan");
          if (!allProperties[i].cdesc[j].unit.empty()) {
            tcd->rwKeywordSet().define("UNIT", allProperties[i].cdesc[j].unit);
          };
          break;
        case columnDescr::CTAD:
          tcd = new ArrayColumnDesc<double>(allProperties[i].cdesc[j].colName, "",
                                            "IncrementalStMan", "IncrementalStMan", 1);
          if (!allProperties[i].cdesc[j].unit.empty()) {
            tcd->rwKeywordSet().define("UNIT", allProperties[i].cdesc[j].unit);
          };
          break;
        default:
          throw(AipsError("Program error: undefined column type used"));
          break;
      };
      properties[allProperties[i].type].td->addColumn(*tcd);
      delete tcd;
      tcd = nullptr;
    };
  };

  // Create format descriptors
  for (unsigned int i = 0;; ++i) {
    if (allProperties[i].type.empty()) break;      // End of list
    if (!allProperties[i].formatString) continue;  // No format given
    // Split the long format
    vector<std::string> tmp;
    if (!split_data(tmp, *allProperties[i].formatString)) tmp.resize(0);
    unsigned int off(0);
    for (unsigned int j = 0; j < tmp.size(); ++j) {
      formatDescr fd = {formatDescr::X, off, 0};
      if (upcase(tmp[j]) == "X")
        fd.n = 1;
      else if (upcase(tmp[j]) == "A")
        fd.n = 1;
      else if (tmp[j].size() < 2)
        throw(AipsError("Illegal Format specifier"));
      else {
        fd.n = int_data(tmp[j].substr(1));
        if (upcase(tmp[j])[0] == 'X')
          ;
        else if (upcase(tmp[j])[0] == 'A')
          fd.form = formatDescr::A;
        else if (upcase(tmp[j])[0] == 'I')
          fd.form = formatDescr::I;
        else if (upcase(tmp[j])[0] == 'F')
          fd.form = formatDescr::F;
        else
          throw(AipsError("Unknown  Format specifier"));
      };
      off += fd.n;
      if (fd.form != formatDescr::X) properties[allProperties[i].type].fdesc.push_back(fd);
    };
  };

  // Create info vector
  for (unsigned int i = 0;; ++i) {
    if (allProperties[i].type.empty()) break;     // End of list
    if (allProperties[i].info.empty()) continue;  // No info given
    // Split the info fields
    if (!split_data(properties[allProperties[i].type].vinfo, allProperties[i].info)) {
      properties[allProperties[i].type].vinfo.resize(0);
    };
  };
}

// Remove columns
void rmColumns(Table *, tableProperties &tprop) {
  for (unsigned int j = 0; j < tprop.columns.size(); ++j) {
    delete tprop.columns[j];
    tprop.columns[j] = nullptr;
  };
  tprop.columns.resize(0);
}

// Create columns
void createColumns(Table *tab, tableProperties &tprop) {
  rmColumns(tab, tprop);
  for (unsigned int j = 0; j < tprop.colnames.size(); ++j) {
    switch (tprop.cdesc[j].colType) {
      case columnDescr::CTD:
        tprop.columns.push_back(new ScalarColumn<double>(*tab, tprop.colnames[j]));
        break;
      case columnDescr::CTI:
        tprop.columns.push_back(new ScalarColumn<int>(*tab, tprop.colnames[j]));
        break;
      case columnDescr::CTS:
        tprop.columns.push_back(new ScalarColumn<std::string>(*tab, tprop.colnames[j]));
        break;
      case columnDescr::CTAD:
        tprop.columns.push_back(new ArrayColumn<double>(*tab, tprop.colnames[j]));
        break;
      default:
        throw(AipsError("Program error: undefined column type used"));
        break;
    };
  };
}

//*************************************************************************//
// General support routines
//*************************************************************************//

// Match a string (non-case sensitive) to a list
std::string minimaxNC(const std::string &in, const vector<std::string> &tname) {
  std::string a;
  std::string b;
  unsigned int N_name(tname.size());
  unsigned int i(0);
  a = upcase(in);
  // Exact fit?
  for (i = 0; i < N_name; i++)
    if (a == upcase(tname[i])) break;
  // Now look for partial
  if (i >= N_name) {
    size_t ia, ib;
    ia = a.length();
    for (i = 0; i < N_name; i++) {
      ib = tname[i].length();
      ib = ia < ib ? ia : ib;
      b = upcase(tname[i]);
      if (ia == ib && a.substr(0, ib) == b.substr(0, ib)) {
        unsigned int j;
        // Look for more partials
        for (j = i + 1; j < N_name; j++) {
          ib = tname[j].length();
          ib = ia < ib ? ia : ib;
          b = upcase(tname[j]);
          if (ia == ib && a.substr(0, ib) == b.substr(0, ib)) break;
        };
        // Found duplicate
        if (j < N_name) i = N_name;
        break;
      };
    };
  };
  if (i < N_name) return tname[i];
  return "";
}

std::string boolToString(bool yn) { return (yn ? std::string("y") : std::string("n")); }

std::string uIntToString(unsigned int yn) {
  std::string out;
  ostringstream sout(out);
  sout << yn;
  return sout.str();
}

std::string blockIntToString(Block<int> yn) {
  std::string out;
  for (unsigned int i = 0; i < yn.nelements(); ++i) {
    if (i > 0) out += ",";
    out += uIntToString(static_cast<unsigned int>(yn[i]));
  };
  return out;
}

unsigned int StringToUInt(std::string s) {
  unsigned int out;
  istringstream ss(s);
  ss >> out;
  return out;
}

// Get today's MJD
double today_mjd() { return (floor(today_now())); }

// Get now as MJD
double today_now() {
  Quantity qdat;
  if (!Quantity::read(qdat, "today")) {
    throw(AipsError("Problems obtaining current time"));
  };
  return (qdat.getValue("d"));
}

// Get string from date
std::string date_string(double date) {
  return (MVTime(date).string((MVTime::formatTypes)(MVTime::YMD | MVTime::CLEAN), 4));
}

// Get version string
std::string version_string(double vs, unsigned int w, unsigned int p) {
  std::string out;
  ostringstream sout(out);
  sout.setf(ios::fixed, ios::floatfield);
  sout << setw(w) << setfill('0') << setprecision(p) << vs;
  return sout.str();
}

// Split line (at pattern) into vector of strings.
bool split_data(vector<std::string> &out, const std::string &in, const Regex &pat) {
  out.resize(0);
  const int maxn = 100;
  std::string sout[maxn];
  int N = split(in, sout, maxn, pat);
  for (int i = 0; i < N; ++i)
    if (!sout[i].empty()) out.push_back(sout[i]);
  if (out.size() == 0 || N == maxn) return false;
  return true;
}

// Make Double from string
double double_data(const std::string &in) {
  Regex tst(RXdouble);
  double x;
  int mlen;
  if (tst.find(in.c_str(), in.size(), mlen) == std::string::npos)
    x = 0;
  else {
    std::string tmp(in);
    if (int(tmp.size()) > mlen && (tmp[mlen] == 'D' || tmp[mlen] == 'd')) tmp[mlen] = 'e';
    istringstream(tmp) >> x;
  };
  return x;
}

// Make Int from string
int int_data(const std::string &in) {
  Regex tst(RXint);
  int x;
  int mlen;
  if (tst.find(in.c_str(), in.size(), mlen) == std::string::npos)
    x = 0;
  else
    istringstream(in) >> x;
  return x;
}

//*************************************************************************//
// Table related routines
//*************************************************************************//

// Test if readable table exists
bool testr_table(const std::string &tnam) { return Table::isReadable(tnam); }

//*************************************************************************//
// Test if table tnam has to be updated. tprop are the table properties;
// inVal the switches
bool testu_table(const tableProperties &tprop, inputValues &inVal) {
  inVal.noup = true;       // Assume no update needed
  inVal.forcedel = false;  // Assume no forced delete
  inVal.lastmjd = 0.0;
  // Find if update needed
  if (inVal.x__fn) {  // Input file expected
    if (File(Path(inVal.in)).isReadable())
      inVal.noup = false;
    else
      cout << "No expected input file " << inVal.in << endl;
  } else if (!testr_table(tprop.tnam))
    inVal.noup = false;  // No table yet
  if (testr_table(tprop.tnam)) {
    Table *tab = openr_table(tprop.tnam);
    inVal.lastmjd = last_mjd(tab);
    if (inVal.noup) {
      if (dget_tversion(tab) < tprop.version) {  // A new program version
        inVal.forcedel = true;
        inVal.noup = false;
      } else if (std::string(inVal.type, 0, 2) == "DE") {
        int uyr = MVTime(inVal.lastmjd).year();
        if (uyr < inVal.derange[1]) {
          // this only guarantees there will be /some/ data from derange[1]
          // but it looks like the DE ascii files finish in December of
          // the expected year so it should be ok.
          inVal.noup = false;
        }
      } else if (tab->nrow() && tprop.updper != 0.0 &&
                 today_mjd() - vsdate_mjd(tab) >= tprop.updper) {
        inVal.noup = false;  // Update period passed
      } else if (tprop.repeat && today_mjd() - inVal.lastmjd > 2 * tprop.updper) {
        inVal.noup = false;  // Update since table out-of-date
      };
    };
    close_table(tprop.tnam, tab, 0, false);
    delete tab;
    tab = nullptr;
  };
  // Find if forced refresh asked
  if (inVal.noup && !inVal.x__rep && inVal.refresh) inVal.noup = false;
  // Find if forced delete necessary
  if (!inVal.forcedel && !inVal.noup && !inVal.x__rep && (inVal.renew || tprop.renew))
    inVal.forcedel = true;
  // Message
  if (inVal.noup) cout << tprop.tnam << " is up-to-date" << endl;
  return true;
}

//*************************************************************************//
// Open readable table
Table *openr_table(const std::string &tnam) {
  if (!testr_table(tnam)) {
    throw(AipsError("Unexpected problem finding table " + tnam));
  };
  return (new Table(tnam));
}

//*************************************************************************//
// Create new table if 'renew' or if not exists; else open existing.
// tnam is full path name; td is table descriptor;
// vs is initial version (normally 1.0);
// title is description; type is short name
Table *create_table(const inputValues &inVal, tableProperties &tprop) {
  // Test existence and renewal
  double vs = 1.0;
  if (testr_table(tprop.tnam)) {
    if (inVal.forcedel || !Table::isWritable(tprop.tnam)) {
      Table t(tprop.tnam);
      vs = int_data(get_version(&t)) + 1.0;
      std::string oldt(tprop.tnam + ".old");
      t.rename(oldt, Table::New);
    };
  };

  // Open existing or new table
  Table *tab;
  TableDesc *td = properties[tprop.type].td;
  if (Table::isWritable(tprop.tnam))
    tab = new Table(tprop.tnam, Table::Update);
  else {
    td->rwKeywordSet().define("VS_CREATE", (date_string(today_now())));
    td->rwKeywordSet().define("VS_DATE", (date_string(today_now())));
    td->rwKeywordSet().define("VS_VERSION", version_string(vs));
    td->rwKeywordSet().define("VS_TYPE", tprop.title);
    td->rwKeywordSet().define("TAB_VERSION", version_string(tprop.version));
    td->rwKeywordSet().define("MJD0", tprop.MJD0);
    td->rwKeywordSet().define("dMJD", tprop.dMJD);
    SetupNewTable newtab(tprop.tnam, *td, Table::New);
    tab = new Table(newtab);
    TableInfo &info = tab->tableInfo();
    info.setType("IERS");
    info.setSubType(tprop.contents);
  };
  return tab;
}

//*************************************************************************//
// Close table tab (with name tnam) and update version (if vsup>0);
// the version date (if timup true);
// and show the table time statistics (if timshow true).
bool close_table(const std::string &tnam, Table *&tab, double vsup, bool timup, bool timshow) {
  double vs = dget_version(tab);
  unsigned int n = tab->nrow();
  int tim(0);
  if (timshow) tim = last_mjd(tab);
  if (vsup > 0) {
    vs += vsup;
    put_version(tab, vs);
  };
  if (timup) put_vsdate(tab);
  delete tab;
  tab = nullptr;
  cout << tnam << " table " << version_string(vs);
  if (timup)
    cout << " now " << n << " entries";
  else
    cout << " has " << n << " entries";
  if (timshow) cout << " until " << tim;
  cout << endl;
  return true;
}

//*************************************************************************//
// Get last MJD in table
int last_mjd(const Table *tab) {
  unsigned int n = tab->nrow();
  double mjd;
  if (n < 1)
    mjd = 0;
  else
    ScalarColumn<double>(*tab, "MJD").get(n - 1, mjd);
  return int(mjd);
}

//*************************************************************************//
// Obtain VS_DATE from table
double vsdate_mjd(const Table *tab) {
  std::string dat;
  tab->keywordSet().get(std::string("VS_DATE"), dat);
  Quantity qdat;
  if (!Quantity::read(qdat, dat)) {
    throw(AipsError("Illegal date in VS_DATE: " + dat));
  };
  return qdat.getValue("d");
}

//*************************************************************************//
// Put VS_DATE in table
void put_vsdate(Table *tab) {
  std::string vs;
  tab->rwKeywordSet().define("VS_DATE", (date_string(today_now())));
}

//*************************************************************************//
// Obtain VS_VERSION from table
std::string get_version(const Table *tab) {
  std::string vs;
  tab->keywordSet().get("VS_VERSION", vs);
  return vs;
}

double dget_version(const Table *tab) { return double_data(get_version(tab)); }

//*************************************************************************//
// Put VS_VERSION in table
void put_version(Table *tab, double vs) {
  tab->rwKeywordSet().define("VS_VERSION", version_string(vs));
}

//*************************************************************************//
// Obtain TAB_VERSION from table
std::string get_tversion(const Table *tab) {
  std::string vs;
  if (tab->keywordSet().isDefined("TAB_VERSION")) {
    tab->keywordSet().get("TAB_VERSION", vs);
  } else
    vs = "0";
  return vs;
}

//*************************************************************************//
double dget_tversion(const Table *tab) { return double_data(get_tversion(tab)); }

//*************************************************************************//
// Put TAB_VERSION in table
void put_tversion(Table *tab, double vs) {
  tab->rwKeywordSet().define("TAB_VERSION", version_string(vs));
}

//*************************************************************************//
// File read/write
//*************************************************************************//

// Read data from ascii input file. The table (for reference only) is tnam;
// input file is inpath; out is vector of file lines.
bool read_data(vector<std::string> &out, const std::string &, const Path &in, bool del = true) {
  out.resize(0);
  ifstream infile(in.absoluteName().c_str());
  if (!infile) {
    throw(AipsError("Cannot open the input data file " + in.absoluteName()));
  };
  std::string line;
  while (getline(infile, line)) out.push_back(line);
  infile.clear();
  infile.close();
  // Remove file if asked for
  if (del) {
    remove(in.absoluteName().c_str());
  };
  return true;
}

bool read_line(vector<std::string> &out, ifstream &infile) {
  std::string line;
  out.resize(0);
  if (getline(infile, line))
    split_data(out, line);
  else
    return false;
  return true;
}

//*************************************************************************//
// Write the measuresdata rc file.
bool writeLink(const tableProperties &tprop, const inputValues &inVal) {
  Path pout(inVal.ofile);
  ofstream ofile(pout.absoluteName().c_str());
  if (!ofile) return false;
  if (inVal.end)
    ofile << "status: end" << endl;
  else {
    ofile << "status: cont" << endl;
    ofile << tprop.connectAs << ": " << tprop.fileAddress[0] << endl;
    ofile << "dir: " << tprop.fileAddress[1] << endl;
    ofile << "file: " << tprop.fileAddress[2] << endl;
    ofile << "data: " << tprop.protoc << endl;
    ofile << "arg: " << " in=" << tprop.fileAddress[2] << " refresh=" << boolToString(inVal.refresh)
          << " renew=" << boolToString(inVal.renew) << " type=" << inVal.fulltype
          << " derange=" << blockIntToString(inVal.derange) << " x__n=" << inVal.x__n
          << " x__fn=" << boolToString(true) << " x__rep=" << boolToString(inVal.x__rep)
          << " x__val=";
    for (unsigned int i = 0; i < inVal.x__val.size(); ++i) {
      if (i) ofile << ",";
      ///      ofile << version_string(inVal.x__val[i], 15, 6);
      ofile << setfill('0') << setprecision(6) << inVal.x__val[i];
    };
    ofile << endl;
  };
  ofile.close();
  return true;
}

//*************************************************************************//
// Routines to fill tables
//*************************************************************************//

// Fill geodetic/TAI_UTC table
bool TAI_UTC(tableProperties &tprop, inputValues &inVal) {
  // Test if to update
  if (testu_table(tprop, inVal) && inVal.noup) return true;

  // Check if in present and to be used
  if (inVal.testOnly || !inVal.x__fn) return true;

  // Read the data file
  vector<std::string> lines;
  read_data(lines, tprop.tnam, Path(inVal.in), true);

  // Split data lines into fields
  vector<vector<std::string>> fields;
  vector<std::string> field;
  for (unsigned int i = 0; i < lines.size(); ++i) {
    if (split_data(field, lines[i])) fields.push_back(field);
  };

  // Check format.
  if (fields.size() < 10 || fields[0].size() < 15 || fields[0].size() != fields.back().size()) {
    throw(AipsError("Incorrect input file for " + tprop.tnam));
  };

  // Create table fields
  vector<vector<double>> allcol;
  for (unsigned int j = 0; j < tprop.colnames.size(); ++j) {
    allcol.push_back(vector<double>());
  };
  for (unsigned int i = 0; i < fields.size(); ++i) {
    for (unsigned int j = 0; j < tprop.colnames.size(); ++j) {
      allcol[j].push_back(double_data(fields[i][tprop.colids[j]]));
    };
    allcol[0][i] -= 2400000.5;
  };

  // Test looks
  if (allcol[0][0] != 37300 || allcol[3][0] != 0.001296) {
    throw(AipsError("Format for data file incorrect for " + tprop.tnam));
  };

  // Create table
  Table *tab = create_table(inVal, tprop);

  // Fill data
  tab->addRow((allcol[0].size() - tab->nrow()));
  createColumns(tab, tprop);
  for (unsigned int i = 0; i < allcol[0].size(); ++i) {
    for (unsigned int j = 0; j < tprop.columns.size(); ++j) {
      tprop.columns[j]->putScalar(i, allcol[j][i]);
    };
  };
  rmColumns(tab, tprop);

  // Ready
  close_table(tprop.tnam, tab, 0.0001);

  // OK
  return true;
}

//*************************************************************************//

// Fill geodetic/IERSeop97 table
bool IERSeop97(tableProperties &tprop, inputValues &inVal) { return IERSeop(tprop, inVal); }

//*************************************************************************//

// Fill geodetic/IERSeop2000 table
bool IERSeop2000(tableProperties &tprop, inputValues &inVal) { return IERSeop(tprop, inVal); }

//*************************************************************************//

// Fill eop table
bool IERSeop(tableProperties &tprop, inputValues &inVal) {
  // Test if to update
  if (testu_table(tprop, inVal) && inVal.noup) return true;
  ;
  ;
  // Determine what to read next
  double ml = max(double(inVal.lastmjd), tprop.MJD0);

  // Check if in present and to be used
  if (inVal.testOnly || !inVal.x__fn || tprop.fileAddress[2] != inVal.in) return true;

  // Read the data file
  vector<std::string> lines;
  read_data(lines, tprop.tnam, Path(inVal.in), true);

  // Split data lines into fields
  vector<vector<std::string>> fields;
  vector<std::string> field;
  for (unsigned int i = 0; i < lines.size(); ++i) {
    if (split_data(field, lines[i])) fields.push_back(field);
  };

  // Check format file
  unsigned int j = fields.size();
  while (j >= 20 && fields[j - 1].size() < 2) --j;  // Strip trailing lines

  unsigned int ncol = *max_element(tprop.colids.begin(), tprop.colids.end()) + 1;

  if (fields.size() < 20 || fields[j - 2].size() != ncol) {
    throw(AipsError("Incorrect input file for " + tprop.tnam));
  };

  // Create table fields
  vector<vector<double>> allcol;
  for (unsigned int j = 0; j < tprop.colnames.size(); ++j) {
    allcol.push_back(vector<double>());
  };
  for (unsigned int i = 0; i < fields.size(); ++i) {
    if (fields[i].size() != 0 and fields[i][0] == "#") continue;
    if (fields[i].size() == ncol) {
      for (unsigned int j = 0; j < tprop.colnames.size(); ++j) {
        allcol[j].push_back(double_data(fields[i][tprop.colids[j]]));
      };
    };
  };

  // Create table
  Table *tab = create_table(inVal, tprop);

  // Fill table
  if (allcol[0].back() - ml > 0) {
    tab->addRow(int(allcol[0].back() - ml));
    createColumns(tab, tprop);
    for (unsigned int i = 0; i < allcol[0].size(); ++i) {
      if (allcol[0][i] > ml) {
        unsigned int k = int(allcol[0][i] - tprop.MJD0 - 1);
        for (unsigned int j = 0; j < tprop.columns.size(); ++j) {
          tprop.columns[j]->putScalar(k, allcol[j][i]);
        };
      };
    };
    rmColumns(tab, tprop);
  };

  // Ready
  close_table(tprop.tnam, tab, 0.0001);

  // OK
  return true;
}

//*************************************************************************//

// Fill geodetic/IERSpredict table
bool IERSpredict(tableProperties &tprop, inputValues &inVal) { return IERSpred(tprop, inVal); }

//*************************************************************************//

// Fill geodetic/IERSpredict2000 table
bool IERSpredict2000(tableProperties &tprop, inputValues &inVal) { return IERSpred(tprop, inVal); }

//*************************************************************************//

// Fill predict table
bool IERSpred(tableProperties &tprop, inputValues &inVal) {
  // Test if to update
  if (testu_table(tprop, inVal) && inVal.noup) return true;

  // Check if in present and to be used
  if (inVal.testOnly || !inVal.x__fn) return true;

  // Read the data file
  vector<std::string> lines;
  read_data(lines, tprop.tnam, Path(inVal.in), true);

  // Split data lines into fields
  vector<vector<std::string>> fields;
  vector<std::string> field;
  for (unsigned int i = 0; i < lines.size(); ++i) {
    if (lines[i].size() >= tprop.fdesc.back().start + tprop.fdesc.back().n) {
      field.resize(0);
      for (unsigned int j = 0; j < tprop.fdesc.size(); ++j) {
        if (tprop.fdesc[j].start < lines[i].size())
          field.push_back(lines[i].substr(tprop.fdesc[j].start, tprop.fdesc[j].n));
        else
          fields.emplace_back();
      };
      fields.push_back(field);
    };
  };

  // Create table fields
  vector<vector<double>> allcol;
  for (unsigned int j = 0; j < tprop.colnames.size(); ++j) {
    allcol.push_back(vector<double>());
  };
  for (unsigned int i = 0; i < fields.size(); ++i) {
    for (unsigned int j = 0; j < tprop.colnames.size(); ++j) {
      allcol[j].push_back(double_data(fields[i][tprop.colids[j]]));
    };
    allcol[7][i] /= 1000.0;  // Make s
    allcol[8][i] /= 1000.0;
  };

  // Create table
  bool olddel(inVal.forcedel);                              // Old force delete
  if (allcol[0][0] > inVal.lastmjd) inVal.forcedel = true;  // Old one too old
  Table *tab = create_table(inVal, tprop);
  inVal.forcedel = olddel;  // Restore
  inVal.lastmjd = last_mjd(tab);

  // Fill table
  tab->keywordSet().get("MJD0", tprop.MJD0);
  if (tprop.MJD0 <= 0) tprop.MJD0 = allcol[0][0] - 1;
  tab->rwKeywordSet().define("MJD0", tprop.MJD0);
  double ml = max(double(inVal.lastmjd), tprop.MJD0);
  if (allcol[0].back() - ml > 0) {
    tab->addRow(int(allcol[0].back() - ml));
    createColumns(tab, tprop);
    for (unsigned int i = 0; i < allcol[0].size(); ++i) {
      if (allcol[0][i] > ml) {
        unsigned int k = int(allcol[0][i] - tprop.MJD0 - 1);
        for (unsigned int j = 0; j < tprop.columns.size(); ++j) {
          tprop.columns[j]->putScalar(k, allcol[j][i]);
        };
      };
    };
    rmColumns(tab, tprop);
  };

  // Ready
  close_table(tprop.tnam, tab, 0.0001);

  // OK
  return true;
}

//*************************************************************************//

// Fill geodetic/IGRF table
bool IGRF(tableProperties &tprop, inputValues &inVal) {
  // Test if to update
  if (testu_table(tprop, inVal) && inVal.noup) return true;

  // Check if in present and to be used
  if (inVal.testOnly || !inVal.x__fn) return true;

  // Read the data file
  vector<std::string> lines;
  read_data(lines, tprop.tnam, Path(inVal.in), true);

  // Split data lines into fields
  vector<vector<std::string>> fields;
  vector<std::string> field;
  unsigned int expsize = tprop.fdesc.back().start + tprop.fdesc.back().n;  // Size
  for (unsigned int i = 0; i < lines.size(); ++i) {
    if (lines[i].size() > 180) {
      if (lines[i].size() < expsize) lines[i].resize(expsize, ' ');
      field.resize(0);
      for (unsigned int j = 0; j < tprop.fdesc.size(); ++j) {
        field.push_back(lines[i].substr(tprop.fdesc[j].start, tprop.fdesc[j].n));
      };
      fields.push_back(field);
    };
  };

  // Create table fields
  vector<vector<double>> allcol;
  unsigned int n(0);  // Number of coefficients
  unsigned int m(0);
  for (unsigned int i = 0; i < fields.size(); ++i) {
    if (int_data(fields[i][1]) > 0) {  // Found field
      n = int_data(fields[i][1]);
      m = int_data(fields[i][2]);
      vector<double> coldat;
      for (unsigned int j = 3; j < tprop.fdesc.size(); ++j) {
        coldat.push_back(double_data(fields[i][j]));
      };
      allcol.push_back(coldat);
    };
  };
  if (n == 0 || n != m) {
    throw(
        AipsError("IGRF data has incorrect nm pair: " + uIntToString(n) + ", " + uIntToString(m)));
  };
  if (allcol.size() != n * (n + 2)) {
    throw(AipsError("IGRF data has incorrect number of entries: " + uIntToString(allcol.size()) +
                    " for nm"));
  };

  // Create table
  Table *tab = create_table(inVal, tprop);

  // Fill table
  tab->addRow((allcol[0].size() - tab->nrow() - 1));
  createColumns(tab, tprop);
  for (unsigned int i = 0; i < allcol[0].size() - 1; ++i) {
    tprop.columns[0]->putScalar(i, (tprop.MJD0 + 5 * (i + 1) * 365.25));
    vector<double> col;
    for (unsigned int j = 0; j < allcol.size(); ++j) col.push_back(allcol[j][i]);
    Vector<double> Vcol(col);
    static_cast<ArrayColumn<double> *>(tprop.columns[1])->put(i, Vcol);
    col.resize(0);
    if (i == allcol[0].size() - 2) {
      for (unsigned int j = 0; j < allcol.size(); ++j) col.push_back(allcol[j][i + 1]);
    } else {
      for (unsigned int j = 0; j < allcol.size(); ++j) {
        col.push_back(((allcol[j][i + 1] - allcol[j][i]) / 5));
      };
    };
    Vcol = Vector<double>(col);
    static_cast<ArrayColumn<double> *>(tprop.columns[2])->put(i, Vcol);
  };
  rmColumns(tab, tprop);

  // Ready
  close_table(tprop.tnam, tab, 0.0001);

  // OK
  return true;
}

//*************************************************************************//

// Fill JPL planetary tables
const unsigned int DE_FN_INC = 20;  // DE ascii files are for 20 year intervals
bool JPLDE(tableProperties &tprop, inputValues &inVal) {
  /// cout << "--- JPL tables cannot be created yet ----" << endl;;;
  /// return true;;;
  // Test if to update
  if (testu_table(tprop, inVal) && inVal.noup) return true;

  int uyr = 0;  // value will be set from data file name
  // Check if header present
  Path hpath(tprop.vinfo[0]);
  if (hpath.isValid() && File(hpath).exists() && File(hpath).isReadable()) {
    if (inVal.in == tprop.vinfo[0]) {
      // "in" is the header file
      // (first time after header retreival)
      tprop.fileAddress[2] = tprop.vinfo[1];
      int de_syear = int(inVal.derange[0]) / DE_FN_INC * DE_FN_INC;
      tprop.fileAddress[2].replace(4, 4, uIntToString(de_syear));
      return true;
    } else {
      // "in" is a data file
      Path dpath(inVal.in);
      if (dpath.isValid() && File(dpath).exists() && File(dpath).isReadable()) {
        // file data file is present; output the next one to be retrieved
        std::string syr(inVal.in.substr(4, 4));
        uyr = StringToUInt(syr);
        tprop.fileAddress[2] = tprop.vinfo[1];
        tprop.fileAddress[2].replace(4, 4, uIntToString(uyr + DE_FN_INC));
      }  // data file present
    }  // working with data file
  } else {
    tprop.fileAddress[2] = tprop.vinfo[0];
    return true;  // Get header first
  };

  // Dates
  int stdat = int(MVTime(uyr, 1, 1).day());

  // Check if in present and to be used
  if (inVal.testOnly || !inVal.x__fn) return true;

  // Read header
  if (!(hpath.isValid() && File(hpath).exists() && File(hpath).isReadable())) {
    throw(AipsError("Cannot obtain the header file " + tprop.vinfo[0]));
  };
  unsigned int ksize(0);
  unsigned int ncoeff(0);
  double stepo(0);
  unsigned int incepo(0);
  vector<std::string> kwnames;
  vector<double> kwval;
  vector<int> ptt;
  Vector<int> pttA;
  vector<std::string> hlines;
  read_data(hlines, tprop.vinfo[0], hpath, false);

  // Split header lines into fields
  vector<vector<std::string>> hfields;
  vector<std::string> field;
  for (unsigned int i = 0; i < hlines.size(); ++i) {
    if (split_data(field, hlines[i])) hfields.push_back(field);
  };

  // Get header info
  unsigned int bl = hfields.size();
  unsigned int bc(0);
  for (; bc < bl; ++bc) {  // Sizes
    if (hfields[bc].size() > 3 && hfields[bc][0] == "KSIZE=") {
      ksize = int_data(hfields[bc][1]);
      ncoeff = int_data(hfields[bc][3]);
      break;
    };
  };
  for (++bc; bc < bl; ++bc) {  // Group 1030: epochs
    if (hfields[bc].size() < 2 || hfields[bc][0] != "GROUP" || hfields[bc][1] != "1030") continue;
    for (++bc; bc < bl; ++bc) {
      if (hfields[bc].size() < 3) continue;
      stepo = double_data(hfields[bc][0]) - 2400000.5;
      incepo = int_data(hfields[bc][2]);
      break;
    };
    break;
  };
  for (++bc; bc < bl; ++bc) {  // Group 1040: kw names
    if (hfields[bc].size() < 2 || hfields[bc][0] != "GROUP" || hfields[bc][1] != "1040") continue;
    for (++bc; bc < bl; ++bc) {
      if (hfields[bc].size() < 1 || int_data(hfields[bc][0]) == 0) continue;
      unsigned int n = int_data(hfields[bc][0]);
      for (++bc; bc < bl; ++bc) {
        for (unsigned int j = 0; j < hfields[bc].size() && kwnames.size() < n; ++j) {
          kwnames.push_back(hfields[bc][j]);
        };
        if (kwnames.size() >= n) break;
      };
      break;
    };
    break;
  };
  for (++bc; bc < bl; ++bc) {  // Group 1041: kw values
    if (hfields[bc].size() < 2 || hfields[bc][0] != "GROUP" || hfields[bc][1] != "1041") continue;
    for (++bc; bc < bl; ++bc) {
      if (hfields[bc].size() < 1 || int_data(hfields[bc][0]) == 0) continue;
      unsigned int n = int_data(hfields[bc][0]);
      if (n != kwnames.size()) throw(AipsError(tprop.vinfo[0] + " format error"));
      for (++bc; bc < bl; ++bc) {
        for (unsigned int j = 0; j < hfields[bc].size() && kwval.size() < kwnames.size(); ++j) {
          kwval.push_back(double_data(hfields[bc][j]));
        };
        if (kwval.size() >= kwnames.size()) break;
      };
      break;
    };
    break;
  };
  for (++bc; bc < bl; ++bc) {  // Group 1050: poly coeff
    if (hfields[bc].size() < 2 || hfields[bc][0] != "GROUP" || hfields[bc][1] != "1050") continue;
    for (++bc; bc < bl; ++bc) {
      if (hfields[bc].size() < 1 || int_data(hfields[bc][0]) == 0) continue;
      for (unsigned int j = 0; j < hfields[bc].size() && j < 13; ++j) {
        ptt.push_back(int_data(hfields[bc][j]));
      };
      if (ptt.size() >= 3 * 13) break;
    };
    break;
  };
  if (!ksize || !incepo || kwnames.size() != kwval.size() || ptt.size() != 3 * 13) {
    throw(AipsError("Illegal header file " + tprop.vinfo[0]));
  };
  pttA.resize(ptt.size());
  for (unsigned int i = 0; i < ptt.size(); ++i) pttA[i] = ptt[i];

  // Read data file
  ifstream infile(Path(inVal.in).absoluteName().c_str());
  vector<std::string> line;
  vector<double> allmjd;
  vector<vector<double>> allcol;
  while (read_line(line, infile)) {
    if (line.size() < 2 || int_data(line[1]) != int(ncoeff)) continue;
    double st0 = 0.0;
    vector<double> res;
    while (read_line(line, infile)) {
      for (unsigned int i = 0; i < line.size(); ++i) {
        if (res.size() == 0 && i < 2) {
          if (i == 0) st0 = double_data(line[i]) - 2400000.5;
          continue;
        }
        if (st0 <= inVal.lastmjd) break;
        res.push_back(double_data(line[i]));
      }
      if (st0 <= inVal.lastmjd) break;
      if (res.size() >= ncoeff) {
        res.resize(ncoeff);
        allcol.push_back(res);
        allmjd.push_back(st0);
        break;
      };
    };
  };
  infile.clear();
  infile.close();
  ///  cout << "sz: " << allmjd[0] << ":" << allmjd.size() << ":" << allcol.size() << ":" <<
  ///  allcol[0].size() << endl;;;

  // Create table
  Table *tab = create_table(inVal, tprop);

  // Fill table
  tab->keywordSet().get("MJD0", tprop.MJD0);
  if (tprop.MJD0 <= 0) {
    int istepo(stepo);
    tprop.MJD0 = ((stdat - istepo) / incepo - 1) * incepo + istepo;
  }
  tab->rwKeywordSet().define("MJD0", tprop.MJD0);
  tprop.dMJD = incepo;
  tab->rwKeywordSet().define("dMJD", tprop.dMJD);
  for (unsigned int i = 0; i < kwnames.size(); ++i)
    tab->rwKeywordSet().define(kwnames[i], kwval[i]);
  createColumns(tab, tprop);
  TableColumn tcd = TableColumn(*tab, "x");
  tcd.rwKeywordSet().define("Rows", 3);
  tcd.rwKeywordSet().define("Columns", 13);
  tcd.rwKeywordSet().define("Description", pttA);  ///
  // Data
  unsigned int row_nr = tab->nrow();
  tab->addRow(allmjd.size());
  for (unsigned int i = 0; i < allmjd.size(); ++i) {
    tprop.columns[0]->putScalar(row_nr + i, allmjd[i]);
    Vector<double> colA(allcol[i]);
    static_cast<ArrayColumn<double> *>(tprop.columns[1])->put(row_nr + i, colA);
  };
  rmColumns(tab, tprop);

  // Ready
  close_table(tprop.tnam, tab, 0.0001);

  // OK
  return true;
}

//*************************************************************************//

// Fill JPL DE200 table
bool DE200(tableProperties &tprop, inputValues &inVal) { return JPLDE(tprop, inVal); }

//*************************************************************************//

// Fill JPL DE405 table
bool DE405(tableProperties &tprop, inputValues &inVal) { return JPLDE(tprop, inVal); }

//*************************************************************************//
// Main program
//*************************************************************************//

int main(int argc, const char **argv) {
  try {
    cout << " " << endl;
    cout << "Create data tables for Measures" << endl;
    cout << "-----------------------------------------------" << endl;

    // Make type lists
    makeMaps();

    //*************************************************************************//
    // Program inputs
    //*************************************************************************//

    // Enable input in no-prompt mode
    Input inputs(1);

    // Define the input structure and version
    // Set defaults
    inVal = defVal;
    inVal.derange.resize(2);
    inVal.derange[0] = 1960;
    inVal.derange[1] = Time().year() + 20;
    inputs.version(inVal.appVersion);
    inputs.create("type", inVal.type, "Type of table to create", "string");
    inputs.create("dir", inVal.dir, "Path to data table base directory", "string");
    inputs.create("refresh", boolToString(inVal.refresh), "Force refresh, even when not needed yet",
                  "bool");
    inputs.create("renew", boolToString(inVal.renew),
                  "Force table renew when an update would suffice", "bool");
    inputs.create("derange", blockIntToString(inVal.derange),
                  "Range for JPL DE tables as yyyy,yyyy", "int");
    inputs.create("in", inVal.in, "Hidden: name of input (ASCII) file", "string");
    inputs.create("x__n", uIntToString(inVal.x__n), "Hidden: pointer into execution list", "int");
    inputs.create("x__fn", boolToString(inVal.x__fn), "Hidden: filename should have been given",
                  "bool");
    inputs.create("x__rep", boolToString(inVal.x__rep), "Hidden: in repeating input cycle", "bool");
    inputs.create("param", "", "Parameter values", "string");
    inputs.create("x__val", "", "Parameter values", "string");

    // Fill the input structure from the command line.
    inputs.readArguments(argc, argv);

    // Create output link file ///
    Path pout(inVal.ofile);
    RegularFile fout(pout);
    fout.remove();
    if (!fout.canCreate()) {
      throw(AipsError("Cannot create in ./ the link file " + pout.absoluteName()));
    };

    // Check the type
    inVal.intype = inputs.getString("type");
    cout << "The requested type is: " << inVal.intype << endl;
    if ((inVal.fulltype = minimaxNC(inVal.intype, types)).empty()) {
      throw(AipsError("Unknown type requested"));
    };
    if (multypes.count(inVal.fulltype)) inVal.types = multypes[inVal.fulltype];
    cout << "The processed type[s]:";
    for (unsigned int i = 0; i < inVal.types.size(); ++i) cout << " " << inVal.types[i];
    cout << endl;
    inVal.x__n = inputs.getInt("x__n");
    if (!inVal.types.empty() && inVal.x__n >= inVal.types.size()) {
      throw(AipsError("Program error: pointer outside processing list"));
    };

    // Get DE range
    inVal.derange = inputs.getIntArray("derange");
    if (inVal.derange.nelements() < 2 || inVal.derange[0] >= inVal.derange[1]) {
      throw(AipsError("Illegal DE table range specified"));
    };
    if (std::string(inVal.types[inVal.x__n], 0, 2) == "DE") {
      cout << "The requested DE table range is " << inVal.derange[0] << "-" << inVal.derange[1]
           << endl;
    };

    // Get and check the table directory specification
    inVal.dir = inputs.getString("dir");
    if (inVal.dir == "") {
      throw(AipsError("The data table path must be given"));
    };
    Path dirpath(inVal.dir);
    cout << "The data table directory: " << dirpath.absoluteName() << endl;
    if (!dirpath.isValid()) {
      throw(AipsError("The table directory path is not valid"));
    };
    if (!File(dirpath).exists()) {
      throw(AipsError("The table directory path does not exist"));
    };
    if (!File(dirpath).isWritable()) {
      throw(AipsError("The table directory path is not writable"));
    };

    // Get and check the ASCII input file
    inVal.in = inputs.getString("in");
    inVal.testOnly = true;
    Path inpath;
    if (inVal.in == "-") {
      cout << "Check and request mode only" << endl;
    } else {
      inVal.testOnly = false;
      inpath = Path(inVal.in);
      cout << "The input data file: " << inpath.absoluteName() << endl;
      if (!inpath.isValid()) {
        throw(AipsError("The input data file path is not valid"));
      };
      if (!File(inpath).exists()) {
        throw(AipsError("The input data file does not exist"));
      };
      if (!File(inpath).isReadable()) {
        throw(AipsError("The input data file is not readable"));
      };
    };

    // Get and check flags
    inVal.refresh = inputs.getBool("refresh");
    if (!inVal.refresh)
      cout << "No f";
    else
      cout << "F";
    cout << "orced refresh asked" << endl;

    inVal.renew = inputs.getBool("renew");
    if (!inVal.renew)
      cout << "No e";
    else
      cout << "E";
    cout << "xplicit renew asked" << endl;

    inVal.x__fn = inputs.getBool("x__fn");

    inVal.x__rep = inputs.getBool("x__rep");

    // Get extra parameters
    std::string val = inputs.getString("x__val");
    if (val.empty()) val = inputs.getString("param");
    vector<std::string> out;
    if (split_data(out, val, Regex("[(]"))) {
      val = out[0];
      if (split_data(out, val, Regex("[)]"))) {
        val = out[0];
        if (split_data(out, val, Regex("[,]"))) {
          for (unsigned int i = 0; i < out.size(); ++i) {
            inVal.x__val.push_back(double_data(out[i]));
          };
        };
      };
    };
    if (!inputs.getString("param").empty()) {
      cout << "Given parameters: ";
      for (unsigned int i = 0; i < inVal.x__val.size(); ++i) {
        if (i) cout << ", ";
        cout << inVal.x__val[i];
      };
      cout << endl;
    };

    // Create the full properties
    makeProperties();

  } catch (std::exception &x) {
    cout << x.what() << endl;
    exit(1);
  }

  //*************************************************************************//
  //  Create proper Table[s]
  //*************************************************************************//

  try {
    if (!inVal.types.empty()) {
      inVal.end = true;
      while (inVal.x__n < inVal.types.size()) {
        inVal.type = inVal.types[inVal.x__n];
        ++inVal.x__n;
        if (inVal.x__fn) {
          cout << "Processing " << inVal.type << endl;
        } else {
          cout << "Testing " << inVal.type << endl;
        };
        properties[inVal.type].rout(properties[inVal.type], inVal);
        if (!inVal.noup) {  // Finished one
          if (!inVal.x__fn) {
            inVal.end = false;
            --inVal.x__n;
            break;
          };
          inVal.x__fn = false;
          inVal.x__rep = true;
          if (testu_table(properties[inVal.type], inVal) && !inVal.noup) {  // More to do
            inVal.end = false;
            --inVal.x__n;
            break;
          };
        } else
          inVal.x__fn = false;  // Make sure
        inVal.x__rep = false;
      };
    };
    writeLink(properties[inVal.type], inVal);

    //*************************************************************************//
    // Finish
    //*************************************************************************//

  } catch (std::exception &x) {
    cout << x.what() << endl;
    exit(1);
  }

  cout << "measuresdata ended normally" << endl;
  exit(0);
}
