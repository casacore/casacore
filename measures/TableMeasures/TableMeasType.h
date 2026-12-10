// # TableMeasType.h: Encapsulates the Measures type in the TableMeasDesc.
// # Copyright (C) 1999,2000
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

#ifndef MEASURES_TABLEMEASTYPE_H
#define MEASURES_TABLEMEASTYPE_H

// # Includes
#include <casacore/casa/aips.h>
#include <casacore/measures/Measures/MeasureHolder.h>

#include <string>

namespace casacore {  // # NAMESPACE CASACORE - BEGIN

// # Forward Declarations
class Table;
class RecordInterface;

// <summary>
// Definition of a Measure column in a Table.
// </summary>

// <use visibility=local>

// <reviewed reviewer="Bob Garwood" date="1999/12/23" tests="tTableMeasures.cc">
// </reviewed>

// <prerequisite>
// # Classes you should understand before using this one.
//   <li> <linkto module=Measures>Measures</linkto>
//   <li> <linkto module=Tables>Tables</linkto>
// </prerequisite>

// <synopsis>
// This class is a helper class for
// <linkto class=TableMeasDescBase>TableMeasDescBase</linkto>
// to know the type of measure it is dealing with.
// <br>It eases the process of converting reference codes to their strings
// and vice-versa. It also writes the measure type to a record to assist
// in making table measure definitions persistent.
// </synopsis>

// <example>
// Create the object for an epoch measure.
// TableMeasType mtype (MEpoch());
// // Get the code for the given string.
// uInt code = mtype.refCode ("UTC");
// </example>

// <motivation>
// Creating the required keyword for the definition of a Measure
// in a Table is somewhat complicated. This class assists in that
// process.
// </motivation>
//
// # <todo asof="$DATE:$">
// # A List of bugs, limitations, extensions or planned refinements.
// # </todo>

class TableMeasType {
 public:
  TableMeasType();

  // Construct from the given type of measure.
  explicit TableMeasType(const Measure&);

  // Copy constructor (copy semantics).
  TableMeasType(const TableMeasType& that);

  ~TableMeasType();

  // Assignment operator (copy semantics)
  TableMeasType& operator=(const TableMeasType& that);

  // Returns the descriptor's measure type as a String.
  const std::string& type() const;

  // Translates the refCode for the descriptors measure type.
  const std::string& refType(unsigned int refCode) const;

  // Returns the reference code for this object given a string.  Throws
  // an exception if the refString is invalid for this object.
  unsigned int refCode(const std::string& refString) const;

  // Creates a record from the MeasureHolder.
  void toRecord(RecordInterface& rec);

 private:
  int itsNtypes;                // # number of refcodes/strings
  const std::string* itsStypes;      // # refcode strings
  const unsigned int* itsTyps;  // # refcodes
  MeasureHolder itsMeasHolder;  // # Holds the measure
};

}  // namespace casacore

#endif
