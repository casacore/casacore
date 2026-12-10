// # CopyRecord.h: Copy fields from a Record to a table or other record.
// # Copyright (C) 1995,1996,1997,1999,2000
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

#ifndef FITS_COPYRECORD_H
#define FITS_COPYRECORD_H

#include <casacore/casa/aips.h>
#include <casacore/casa/Arrays/ArrayFwd.h>
#include <casacore/casa/Containers/Block.h>
#include <casacore/casa/Containers/RecordField.h>

#include <string>

namespace casacore {  // # NAMESPACE CASACORE - BEGIN

// # Forward Declarations

class Table;
class TableDesc;
class RecordInterface;
class RecordDesc;
template <class T>
class ScalarColumn;
template <class T>
class ArrayColumn;

// <summary>
// Copies fields from a Record to columns of a Table.
// </summary>

// <use visibility=export>

// <reviewed reviewer="" date="yyyy/mm/dd" tests="" demos="">
// </reviewed>

// <prerequisite>
//   <li> Record
//   <li> Table
// </prerequisite>
//
// <etymology>
// </etymology>
//
// <synopsis>
// </synopsis>
//
// <example>
// </example>
//
// <motivation>
// This class should be generalized, and made better. It is the analog of
// RowCopier, i.e. it copies all the fields from some Record to certain
// columns of a table. The mapping from fields to columns occurs at
// construction of the CopyRecordToTable object.
// </motivation>

class CopyRecordToTable {
 public:
  // Set the mapping between fields and columns. In particular,
  // inputMap(fieldNumber) -> columnNumber.
  CopyRecordToTable(Table &outputTable, const RecordInterface &inputBuffer,
                    const Vector<int> inputMap);

  // assignment constructor, reference semantics
  CopyRecordToTable(const CopyRecordToTable &other);

  ~CopyRecordToTable();

  // assignment operator, reference semantics
  CopyRecordToTable &operator=(const CopyRecordToTable &other);

  // Copy from the record (which must still exist) to the given row number
  // of the table (which must also still exist).
  void copy(unsigned int rownr);

 private:
  // We could just have a TableColumn for scalars, but we'd need all of
  // the array types anyway.
  Block<ScalarColumn<bool> *> table_bool;
  Block<ScalarColumn<unsigned char> *> table_char;
  Block<ScalarColumn<short> *> table_short;
  Block<ScalarColumn<int> *> table_int;
  Block<ScalarColumn<float> *> table_float;
  Block<ScalarColumn<double> *> table_double;
  Block<ScalarColumn<Complex> *> table_complex;
  Block<ScalarColumn<DComplex> *> table_dcomplex;
  Block<ScalarColumn<std::string> *> table_string;
  Block<ArrayColumn<bool> *> table_array_bool;
  Block<ArrayColumn<unsigned char> *> table_array_char;
  Block<ArrayColumn<short> *> table_array_short;
  Block<ArrayColumn<int> *> table_array_int;
  Block<ArrayColumn<float> *> table_array_float;
  Block<ArrayColumn<double> *> table_array_double;
  Block<ArrayColumn<Complex> *> table_array_complex;
  Block<ArrayColumn<DComplex> *> table_array_dcomplex;
  Block<ArrayColumn<std::string> *> table_array_string;

  Block<RORecordFieldPtr<bool>> record_bool;
  Block<RORecordFieldPtr<unsigned char>> record_char;
  Block<RORecordFieldPtr<short>> record_short;
  Block<RORecordFieldPtr<int>> record_int;
  Block<RORecordFieldPtr<float>> record_float;
  Block<RORecordFieldPtr<double>> record_double;
  Block<RORecordFieldPtr<Complex>> record_complex;
  Block<RORecordFieldPtr<DComplex>> record_dcomplex;
  Block<RORecordFieldPtr<std::string>> record_string;
  Block<RORecordFieldPtr<Array<bool>>> record_array_bool;
  Block<RORecordFieldPtr<Array<unsigned char>>> record_array_char;
  Block<RORecordFieldPtr<Array<short>>> record_array_short;
  Block<RORecordFieldPtr<Array<int>>> record_array_int;
  Block<RORecordFieldPtr<Array<float>>> record_array_float;
  Block<RORecordFieldPtr<Array<double>>> record_array_double;
  Block<RORecordFieldPtr<Array<Complex>>> record_array_complex;
  Block<RORecordFieldPtr<Array<DComplex>>> record_array_dcomplex;
  Block<RORecordFieldPtr<Array<std::string>>> record_array_string;

  void clearAll();

  // Undefined and inaccessible
  CopyRecordToTable();
};

// #!                        global functions

// This function probably doesn't belong here, but I'm not yet sure where it does belong.
// This function adds all the fields in recordDescription to tableDescription, prefixed by "prefix".
// If prefix is empty, nothing is prepended
// otherwise the string prefix + "_" is prepended to each RecordFieldPtr name in
// constructing the TableDesc
void addRecordDesc(TableDesc &tableDescription, const RecordDesc &recordDescription,
                   const std::string &prefix);

// <summary>
// Copies fields between Records, possibly to fields with another name.
// </summary>

// <use visibility=export>

// <reviewed reviewer="" date="yyyy/mm/dd" tests="" demos="">
// </reviewed>

// <prerequisite>
//   <li> Record
// </prerequisite>
//
// <etymology>
// </etymology>
//
// <synopsis>
// </synopsis>
//
// <example>
// </example>
//
// <motivation>
// </motivation>

class CopyRecordToRecord {
 public:
  // Set the mapping between fields and columns. In particular,
  // inputMap(fieldNumber) -> outputFieldNumber.
  CopyRecordToRecord(RecordInterface &outputBuffer, const RecordInterface &inputBuffer,
                     const Vector<int> inputMap);

  ~CopyRecordToRecord();

  // Copy from the record (which must still exist) to the
  // output record (which must also still exist).
  void copy();

 private:
  // Undefined and inaccessible
  CopyRecordToRecord();
  CopyRecordToRecord(const CopyRecordToRecord &);
  CopyRecordToRecord &operator=(const CopyRecordToRecord &);

  Block<RORecordFieldPtr<bool>> in_record_bool;
  Block<RORecordFieldPtr<unsigned char>> in_record_char;
  Block<RORecordFieldPtr<short>> in_record_short;
  Block<RORecordFieldPtr<int>> in_record_int;
  Block<RORecordFieldPtr<float>> in_record_float;
  Block<RORecordFieldPtr<double>> in_record_double;
  Block<RORecordFieldPtr<Complex>> in_record_complex;
  Block<RORecordFieldPtr<DComplex>> in_record_dcomplex;
  Block<RORecordFieldPtr<std::string>> in_record_string;
  Block<RORecordFieldPtr<Array<bool>>> in_record_array_bool;
  Block<RORecordFieldPtr<Array<unsigned char>>> in_record_array_char;
  Block<RORecordFieldPtr<Array<short>>> in_record_array_short;
  Block<RORecordFieldPtr<Array<int>>> in_record_array_int;
  Block<RORecordFieldPtr<Array<float>>> in_record_array_float;
  Block<RORecordFieldPtr<Array<double>>> in_record_array_double;
  Block<RORecordFieldPtr<Array<Complex>>> in_record_array_complex;
  Block<RORecordFieldPtr<Array<DComplex>>> in_record_array_dcomplex;
  Block<RORecordFieldPtr<Array<std::string>>> in_record_array_string;

  Block<RecordFieldPtr<bool>> out_record_bool;
  Block<RecordFieldPtr<unsigned char>> out_record_char;
  Block<RecordFieldPtr<short>> out_record_short;
  Block<RecordFieldPtr<int>> out_record_int;
  Block<RecordFieldPtr<float>> out_record_float;
  Block<RecordFieldPtr<double>> out_record_double;
  Block<RecordFieldPtr<Complex>> out_record_complex;
  Block<RecordFieldPtr<DComplex>> out_record_dcomplex;
  Block<RecordFieldPtr<std::string>> out_record_string;
  Block<RecordFieldPtr<Array<bool>>> out_record_array_bool;
  Block<RecordFieldPtr<Array<unsigned char>>> out_record_array_char;
  Block<RecordFieldPtr<Array<short>>> out_record_array_short;
  Block<RecordFieldPtr<Array<int>>> out_record_array_int;
  Block<RecordFieldPtr<Array<float>>> out_record_array_float;
  Block<RecordFieldPtr<Array<double>>> out_record_array_double;
  Block<RecordFieldPtr<Array<Complex>>> out_record_array_complex;
  Block<RecordFieldPtr<Array<DComplex>>> out_record_array_dcomplex;
  Block<RecordFieldPtr<Array<std::string>>> out_record_array_string;
};

}  // namespace casacore

#endif
