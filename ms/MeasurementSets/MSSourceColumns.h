// # MSSourceColumns.h: provides easy access to MSSource columns
// # Copyright (C) 1996,1999,2000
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

#ifndef MS_MSSOURCECOLUMNS_H
#define MS_MSSOURCECOLUMNS_H

#include <casacore/casa/aips.h>
#include <casacore/measures/Measures/MDirection.h>
#include <casacore/measures/Measures/MEpoch.h>
#include <casacore/measures/Measures/MFrequency.h>
#include <casacore/measures/Measures/MPosition.h>
#include <casacore/measures/Measures/MRadialVelocity.h>
#include <casacore/measures/Measures/MCDirection.h>
#include <casacore/measures/Measures/MCEpoch.h>
#include <casacore/measures/Measures/MCFrequency.h>
#include <casacore/measures/Measures/MCPosition.h>
#include <casacore/measures/Measures/MCRadialVelocity.h>
#include <casacore/measures/TableMeasures/ArrayMeasColumn.h>
#include <casacore/measures/TableMeasures/ArrayQuantColumn.h>
#include <casacore/measures/TableMeasures/ScalarMeasColumn.h>
#include <casacore/measures/TableMeasures/ScalarQuantColumn.h>
#include <casacore/tables/Tables/ArrayColumn.h>
#include <casacore/tables/Tables/ScalarColumn.h>
#include <casacore/tables/Tables/TableRecord.h>
#include <casacore/casa/BasicSL/String.h>

#include <string>

namespace casacore {  // # NAMESPACE CASACORE - BEGIN

class MSSource;

// <summary>
// A class to provide easy access to MSSource columns
// </summary>

// <use visibility=export>

// <reviewed reviewer="Bob Garwood" date="1997/02/01" tests="" demos="">
// </reviewed>

// <prerequisite>
//   <li> MSSource
//   <li> ArrayColumn
//   <li> ScalarColumn
// </prerequisite>
//
// <etymology>
// MSSourceColumns stands for MeasurementSet Source Table columns.
// </etymology>
//
// <synopsis>
// This class provides access to the columns in the MSSource Table,
// it does the declaration of all the Scalar and ArrayColumns with the
// correct types, so the application programmer doesn't have to
// worry about getting those right. There is an access function
// for every predefined column. Access to non-predefined columns will still
// have to be done with explicit declarations.
// See <linkto class=MSColumns> MSColumns</linkto> for an example.
// </synopsis>
//
// <motivation>
// See <linkto class=MSColumns> MSColumns</linkto> for the motivation.
// </motivation>

class MSSourceColumns {
 public:
  // Construct from the supplied Table
  MSSourceColumns(const MSSource& msSource);

  // The destructor does nothing special
  ~MSSourceColumns();

  // Is this object defined? (MSSource table is optional)
  bool isNull() const { return isNull_p; }

  // Access to required columns
  // <group>
  ScalarColumn<int>& calibrationGroup() { return calibrationGroup_p; }
  ScalarColumn<std::string>& code() { return code_p; }
  ArrayColumn<double>& direction() { return direction_p; }
  ArrayQuantColumn<double>& directionQuant() { return directionQuant_p; }
  ScalarMeasColumn<MDirection>& directionMeas() { return directionMeas_p; }
  ScalarColumn<double>& interval() { return interval_p; }
  ScalarQuantColumn<double>& intervalQuant() { return intervalQuant_p; }
  ScalarColumn<std::string>& name() { return name_p; }
  ScalarColumn<int>& numLines() { return numLines_p; }
  ArrayColumn<double>& properMotion() { return properMotion_p; }
  ArrayQuantColumn<double>& properMotionQuant() { return properMotionQuant_p; }
  ScalarColumn<int>& sourceId() { return sourceId_p; }
  ScalarColumn<int>& spectralWindowId() { return spectralWindowId_p; }
  ScalarColumn<double>& time() { return time_p; }
  ScalarQuantColumn<double>& timeQuant() { return timeQuant_p; }
  ScalarMeasColumn<MEpoch>& timeMeas() { return timeMeas_p; }
  // </group>

  // Access to optional columns
  // <group>
  ArrayColumn<double>& position() { return position_p; }
  ArrayQuantColumn<double>& positionQuant() { return positionQuant_p; }
  ScalarMeasColumn<MPosition>& positionMeas() { return positionMeas_p; }
  ScalarColumn<int>& pulsarId() { return pulsarId_p; }
  ArrayColumn<double>& restFrequency() { return restFrequency_p; }
  ArrayQuantColumn<double>& restFrequencyQuant() { return restFrequencyQuant_p; }
  ArrayMeasColumn<MFrequency>& restFrequencyMeas() { return restFrequencyMeas_p; }
  ScalarColumn<TableRecord>& sourceModel() { return sourceModel_p; }
  ArrayColumn<double>& sysvel() { return sysvel_p; }
  ArrayQuantColumn<double>& sysvelQuant() { return sysvelQuant_p; }
  ArrayMeasColumn<MRadialVelocity>& sysvelMeas() { return sysvelMeas_p; }
  ArrayColumn<std::string>& transition() { return transition_p; }
  // </group>

  // Const access to required columns
  // <group>
  const ScalarColumn<int>& calibrationGroup() const { return calibrationGroup_p; }
  const ScalarColumn<std::string>& code() const { return code_p; }
  const ArrayColumn<double>& direction() const { return direction_p; }
  const ArrayQuantColumn<double>& directionQuant() const { return directionQuant_p; }
  const ScalarMeasColumn<MDirection>& directionMeas() const { return directionMeas_p; }
  const ScalarColumn<double>& interval() const { return interval_p; }
  const ScalarQuantColumn<double>& intervalQuant() const { return intervalQuant_p; }
  const ScalarColumn<std::string>& name() const { return name_p; }
  const ScalarColumn<int>& numLines() const { return numLines_p; }
  const ArrayColumn<double>& properMotion() const { return properMotion_p; }
  const ArrayQuantColumn<double>& properMotionQuant() const { return properMotionQuant_p; }
  const ScalarColumn<int>& sourceId() const { return sourceId_p; }
  const ScalarColumn<int>& spectralWindowId() const { return spectralWindowId_p; }
  const ScalarColumn<double>& time() const { return time_p; }
  const ScalarQuantColumn<double>& timeQuant() const { return timeQuant_p; }
  const ScalarMeasColumn<MEpoch>& timeMeas() const { return timeMeas_p; }
  // </group>

  // Const access to optional columns
  // <group>
  const ArrayColumn<double>& position() const { return position_p; }
  const ArrayQuantColumn<double>& positionQuant() const { return positionQuant_p; }
  const ScalarMeasColumn<MPosition>& positionMeas() const { return positionMeas_p; }
  const ScalarColumn<int>& pulsarId() const { return pulsarId_p; }
  const ArrayColumn<double>& restFrequency() const { return restFrequency_p; }
  const ArrayQuantColumn<double>& restFrequencyQuant() const { return restFrequencyQuant_p; }
  const ArrayMeasColumn<MFrequency>& restFrequencyMeas() const { return restFrequencyMeas_p; }
  const ScalarColumn<TableRecord>& sourceModel() const { return sourceModel_p; }
  const ArrayColumn<double>& sysvel() const { return sysvel_p; }
  const ArrayQuantColumn<double>& sysvelQuant() const { return sysvelQuant_p; }
  const ArrayMeasColumn<MRadialVelocity>& sysvelMeas() const { return sysvelMeas_p; }
  const ArrayColumn<std::string>& transition() const { return transition_p; }
  // </group>

  // Convenience function that returns the number of rows in any of the
  // columns. Returns zero if the object is null.
  rownr_t nrow() const { return isNull() ? 0 : calibrationGroup_p.nrow(); }

  // set the epoch type for the TIME column.
  // <note role=tip>
  // In principle this function can only be used if the table is empty,
  // otherwise already written values may thereafter have an incorrect
  // reference, offset, or unit.  However, it is possible that part of the
  // table gets written before these values are known.  In that case the
  // reference, offset, or units can be set by using a false
  // <src>tableMustBeEmpty</src> argument.
  // </note>
  void setEpochRef(MEpoch::Types ref, bool tableMustBeEmpty = true);

  // set the direction type for the DIRECTION column. This can only be done
  // when the table has no rows. Trying to do so at other times will throw an
  // exception.
  void setDirectionRef(MDirection::Types ref);

  // set the position type for the POSITION column. This can only be done when
  // the table has no rows. Trying to do so at other times will throw an
  // exception.
  void setPositionRef(MPosition::Types ref);

  // set the frequency type for the REST_FREQUENCY column. Does nothing if this
  // column is not defined. This can only be done when the table has no
  // rows. Trying to do so at other times will throw an exception.
  void setFrequencyRef(MFrequency::Types ref);

  // set the radial velocity type for the SYSVEL column. Does nothing if this
  // column is not defined. This can only be done when the table has no
  // rows. Trying to do so at other times will throw an exception.
  void setRadialVelocityRef(MRadialVelocity::Types ref);

 protected:
  // # default constructor creates a object that is not usable. Use the attach
  // # function correct this.
  MSSourceColumns();

  // # attach this object to the supplied table.
  void attach(const MSSource& msSource);

 private:
  // # Make the assignment operator and the copy constructor private to prevent
  // # any compiler generated one from being used.
  MSSourceColumns(const MSSourceColumns&);
  MSSourceColumns& operator=(const MSSourceColumns&);

  // # Check if any optional columns exist and if so attach them.
  void attachOptionalCols(const MSSource& msSource);

  // # Is the object not attached to a Table.
  bool isNull_p;

  // # required columns
  ScalarColumn<int> calibrationGroup_p;
  ScalarColumn<std::string> code_p;
  ArrayColumn<double> direction_p;
  ScalarColumn<double> interval_p;
  ScalarColumn<std::string> name_p;
  ScalarColumn<int> numLines_p;
  ArrayColumn<double> properMotion_p;
  ScalarColumn<int> sourceId_p;
  ScalarColumn<int> spectralWindowId_p;
  ScalarColumn<double> time_p;
  // # optional columns
  ArrayColumn<double> position_p;
  ScalarColumn<int> pulsarId_p;
  ArrayColumn<double> restFrequency_p;
  ScalarColumn<TableRecord> sourceModel_p;
  ArrayColumn<double> sysvel_p;
  ArrayColumn<std::string> transition_p;

  // # Access to Measure columns
  ScalarMeasColumn<MDirection> directionMeas_p;
  ScalarMeasColumn<MEpoch> timeMeas_p;
  // # Optional Measure columns
  ScalarMeasColumn<MPosition> positionMeas_p;
  ArrayMeasColumn<MFrequency> restFrequencyMeas_p;
  ArrayMeasColumn<MRadialVelocity> sysvelMeas_p;

  // # Access to Quantum columns
  ArrayQuantColumn<double> directionQuant_p;
  ScalarQuantColumn<double> intervalQuant_p;
  ArrayQuantColumn<double> properMotionQuant_p;
  ScalarQuantColumn<double> timeQuant_p;
  // # Optional Quantum columns
  ArrayQuantColumn<double> positionQuant_p;
  ArrayQuantColumn<double> restFrequencyQuant_p;
  ArrayQuantColumn<double> sysvelQuant_p;
};

// # Define the RO version for backward compatibility.
typedef MSSourceColumns ROMSSourceColumns;

}  // namespace casacore

#endif
