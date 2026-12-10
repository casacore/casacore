// # MSAntenna.cc: The MeasurementSet ANTENNA Table
// # Copyright (C) 1996,1998,2000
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

#include <casacore/ms/MeasurementSets/MSAntenna.h>

#include <casacore/casa/BasicSL/String.h>
#include <casacore/tables/Tables/SetupNewTab.h>
#include <casacore/tables/Tables/TableDesc.h>
#include <casacore/tables/Tables/ColDescSet.h>
#include <casacore/tables/Tables/ScaColDesc.h>
#include <casacore/tables/Tables/ArrColDesc.h>
#include <casacore/tables/DataMan/StManAipsIO.h>
#include <casacore/tables/DataMan/ForwardCol.h>
#include <casacore/casa/Arrays/Vector.h>
#include <casacore/casa/Logging/LogIO.h>
#include <casacore/casa/Exceptions/Error.h>

#include <string>

namespace casacore {  // # NAMESPACE CASACORE - BEGIN

MSAntenna::MSAntenna() : hasBeenDestroyed_p(true) {}

MSAntenna::MSAntenna(const std::string &tableName, TableOption option)
    : MSTable<MSAntennaEnums>(tableName, option), hasBeenDestroyed_p(false) {
  // verify that the now opened table is valid
  if (!validate(this->tableDesc()))
    throw(
        AipsError("MSAntenna(String &, TableOption) - "
                  "table is not a valid MSAntenna"));
}

MSAntenna::MSAntenna(const std::string &tableName, const std::string &tableDescName, TableOption option)
    : MSTable<MSAntennaEnums>(tableName, tableDescName, option), hasBeenDestroyed_p(false) {
  // verify that the now opened table is valid
  if (!validate(this->tableDesc()))
    throw(
        AipsError("MSAntenna(String &, String &, TableOption) - "
                  "table is not a valid MSAntenna"));
}

MSAntenna::MSAntenna(SetupNewTable &newTab, rownr_t nrrow, bool initialize)
    : MSTable<MSAntennaEnums>(newTab, nrrow, initialize), hasBeenDestroyed_p(false) {
  // verify that the now opened table is valid
  if (!validate(this->tableDesc()))
    throw(
        AipsError("MSAntenna(SetupNewTable &, rownr_t, Bool) - "
                  "table is not a valid MSAntenna"));
}

MSAntenna::MSAntenna(const Table &table)
    : MSTable<MSAntennaEnums>(table), hasBeenDestroyed_p(false) {
  // verify that the now opened table is valid
  if (!validate(this->tableDesc()))
    throw(
        AipsError("MSAntenna(const Table &) - "
                  "table is not a valid MSAntenna"));
}

MSAntenna::MSAntenna(const MSAntenna &other)
    : MSTable<MSAntennaEnums>(other), hasBeenDestroyed_p(false) {
  // verify that other is valid
  if (&other != this)
    if (!validate(this->tableDesc()))
      throw(
          AipsError("MSAntenna(const MSAntenna &) - "
                    "table is not a valid MSAntenna"));
}

MSAntenna::~MSAntenna() {
  // check to make sure that this MSAntenna is still valid
  if (!hasBeenDestroyed_p && !validate()) {
    // the table is otherwise OK, so ensure that it is written if necessary
    this->flush();
    LogIO os;
    os << LogIO::WARN << "~MSAntenna() - Table written is not a valid MSAntenna" << LogIO::POST;
  }
  hasBeenDestroyed_p = true;
}

MSAntenna &MSAntenna::operator=(const MSAntenna &other) {
  if (&other != this) {
    MSTable<MSAntennaEnums>::operator=(other);
    hasBeenDestroyed_p = other.hasBeenDestroyed_p;
  }
  return *this;
}

MSTableMaps MSAntenna::initMaps() {
  MSTableMaps maps;
  // the PredefinedColumns
  // DISH_DIAMETER
  colMapDef(maps, DISH_DIAMETER, "DISH_DIAMETER", TpDouble, "Physical diameter of dish", "m", "");
  // FLAG_ROW
  colMapDef(maps, FLAG_ROW, "FLAG_ROW", TpBool, "Flag for this row", "", "");
  // MOUNT
  colMapDef(maps, MOUNT, "MOUNT", TpString, "Mount type e.g. alt-az, equatorial, etc.", "", "");
  // NAME
  colMapDef(maps, NAME, "NAME", TpString, "Antenna name, e.g. VLA22, CA03", "", "");
  // OFFSET
  colMapDef(maps, OFFSET, "OFFSET", TpArrayDouble, "Axes offset of mount to FEED REFERENCE point",
            "m", "Position");
  // POSITION
  colMapDef(maps, POSITION, "POSITION", TpArrayDouble, "Antenna X,Y,Z phase reference position",
            "m", "Position");
  // STATION
  colMapDef(maps, STATION, "STATION", TpString, "Station (antenna pad) name", "", "");
  // TYPE
  colMapDef(maps, TYPE, "TYPE", TpString, "Antenna type (e.g. SPACE-BASED)", "", "");

  // Optional columns follow
  // MEAN_ORBIT
  colMapDef(maps, MEAN_ORBIT, "MEAN_ORBIT", TpArrayDouble, "Mean Keplerian elements", "", "");
  // ORBIT_ID
  colMapDef(maps, ORBIT_ID, "ORBIT_ID", TpInt, "index into ORBIT table (ignore if<0)", "", "");
  // PHASED_ARRAY_ID
  colMapDef(maps, PHASED_ARRAY_ID, "PHASED_ARRAY_ID", TpInt, "index into PHASED_ARRAY table", "",
            "");

  // PredefinedKeywords

  // init requiredTableDesc
  // all required keywords
  unsigned int i;
  for (i = UNDEFINED_KEYWORD + 1; i <= NUMBER_PREDEFINED_KEYWORDS; i++) {
    addKeyToDesc(maps, PredefinedKeywords(i));
  }
  // all required columns
  // First define the columns with fixed size arrays
  IPosition shape(1, 3);
  ColumnDesc::Option option = ColumnDesc::Direct;
  addColumnToDesc(maps, OFFSET, shape, option);
  addColumnToDesc(maps, POSITION, shape, option);
  // Now define all other columns (duplicates are skipped)
  for (i = UNDEFINED_COLUMN + 1; i <= NUMBER_REQUIRED_COLUMNS; i++) {
    addColumnToDesc(maps, PredefinedColumns(i));
  }

  return maps;
}

MSAntenna MSAntenna::referenceCopy(const std::string &newTableName,
                                   const Block<std::string> &writableColumns) const {
  return MSAntenna(MSTable<MSAntennaEnums>::referenceCopy(newTableName, writableColumns));
}

}  // namespace casacore
