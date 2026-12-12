// # RecordDescRep.h: Representation of a RecordDesc
// # Copyright (C) 1996,1997,1998,1999,2000,2001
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

#ifndef CASA_RECORDDESCREP_H
#define CASA_RECORDDESCREP_H

// # Includes
#include <casacore/casa/aips.h>
#include <casacore/casa/Utilities/DataType.h>
#include <casacore/casa/Containers/Block.h>
#include <casacore/casa/Arrays/IPosition.h>
#include <casacore/casa/iosfwd.h>
#include <map>
#include <string>

namespace casacore {  // # NAMESPACE CASACORE - BEGIN

// # Forward Declarations
class RecordDesc;
class AipsIO;

// <summary>
// Representation of a RecordDesc
// </summary>

// <use visibility=local>
// <reviewed reviewer="Mark Wieringa" date="1996/04/15" tests="tRecordDesc">
// </reviewed>

// <prerequisite>
//   <li> <linkto group="DataType.h#DataType">DataType</linkto>
//   <li> <linkto class="RecordDesc">RecordDesc</linkto>
// </prerequisite>

// <etymology>
// Rep is an often used abbreviation for representation.
// Thus RecordDescRep is the representation of a RecordDesc.
// </etymology>

// <synopsis>
// RecordDescRep is used by RecordDesc
// to implement its copy-on-write semantics. RecordDesc is the interface
// to the user, while RecordDescRep contains the actual implementation.
// See <linkto class=RecordDesc>RecordDesc</linkto> for a more detailed
// description of a record description.
// </synopsis>

// <example>
// See the example in the description of the
// <linkto class="Record:example1">Record</linkto> class.
// </example>

// <motivation>
// RecordDescRep is needed to make copy-on-write semantics possible in
// class RecordDesc.
// </motivation>

// <todo asof="1995/06/01">
//   <li> Should the strategy wrt. field names be changed (not used in
//        field description equality, must be unique at a given level?).
//   <li> Perhaps we should be able to more conveniently change the description
//        of an existing field.
// </todo>

class RecordDescRep {
 public:
  // Create a description with no fields.
  RecordDescRep();

  // Create a description which is a copy of other.
  RecordDescRep(const RecordDescRep& other);

  // Replace this description with other.
  RecordDescRep& operator=(const RecordDescRep& other);

  virtual ~RecordDescRep();

  // Add scalar or array field. If of array type, the shape is set to [-1],
  // which indicates a variable sized array. Returns the number of fields in
  // the description.
  unsigned int addField(const std::string& fieldName, DataType scalarOrArrayType);

  // Add an array field of the indicated type. The DataType is promoted
  // from a scalar type to an array type if necessary, e.g.,
  // <src>TpInt ->TpArrayInt</src>.  Returns the number of fields in
  // the description.
  unsigned int addArray(const std::string& fieldName, DataType scalarOrArrayType,
                        const IPosition& shape);

  // Add a Record field to the description. This allows hierarchical
  // descriptions to be developed. Returns the number of fields in the
  // description.
  unsigned int addRecord(const std::string& fieldName, const RecordDesc& subDesc);

  // Add a Table field to the description. The Table description has the
  // given name. Returns the number of fields in the description.
  unsigned int addTable(const std::string& fieldName, const std::string& tableDescName);

  // Get the comment for this field.
  const std::string& comment(int whichField) const;

  // Set the comment for this field.
  void setComment(int whichField, const std::string& comment);

  // Set the shape for this field.
  // An exception will be thrown if the field is no array.
  void setShape(int whichField, const IPosition& shape);

  // Merge a single field from other.  If allowDuplicates is true, silently
  // throw away fields if one with the same name and type already exists,
  // otherwise an exception is thrown.  Conflicting types always cause an
  // exception. Returns the number of fields in the description.
  unsigned int mergeField(const RecordDescRep& other, int whichFieldFromOther, int duplicateAction);

  // Add all the fields from another RecordDescRep to the current objects.
  unsigned int merge(const RecordDescRep& other, int duplicateAction);

  // Remove the given field from the description.
  virtual unsigned int removeField(int whichField);

  // Rename the given field.
  virtual void renameField(const std::string& newName, int whichField);

  // Returns the index of the field named fieldName. Returns -1 if fieldName
  // does not exist.
  int fieldNumber(const std::string& fieldName) const;

  // Number of fields in the description.
  unsigned int nfields() const;

  // What is the type of the given field. Returns TpRecord if the field is
  // a sub-Record.
  DataType type(int whichField) const;

  // What is the name of the given field.
  const std::string& name(int whichField) const;

  // Create a name for a field defined by index as *i (similar to glish).
  // It takes care that the resulting name is unique by adding a suffix _j
  // when needed.
  std::string makeName(int whichField) const;

  // Make the given name unique by adding a suffix _j when needed.
  // j is the minimal number needed to make it unique.
  std::string uniqueName(const std::string& name) const;

  // Returns true if whichField is an array.
  bool isArray(int whichField) const;

  // Returns true if whichField is a scalar.
  bool isScalar(int whichField) const;

  // Returns true if whichField is a sub-record.
  bool isSubRecord(int whichField) const;

  // Returns true if whichField is a table.
  bool isTable(int whichField) const;

  // What is the shape of the given field. Returns [1] if the field is a
  // scalar, table or, sub-record, [-1] if it is a variable length array,
  // and the actual shape for a fixed length array.
  const IPosition& shape(int whichField) const;

  // What is the name of the table description associated with a table.
  const std::string& tableDescName(int whichField) const;

  // If whichField is a sub-record with a description,
  // return its description. Otherwise an exception is thrown.
  // <group>
  const RecordDesc& subRecord(int whichField) const;
  RecordDesc& subRecord(int whichField);
  // </group>

  // <group>
  // This and other compare equal if the field types and shapes are identical
  // (recursively if there are described sub-records or tables).
  // The field names are not used.
  bool operator==(const RecordDescRep& other) const;
  bool operator!=(const RecordDescRep& other) const;
  // </group>

  // Test if this description conforms the other.
  // It is similar to operator==. However, a subrecord in that description
  // always conforms an arbitrary (i.e. empty) subrecord in this
  // description.
  // <br>This is used by Record, to see if another record can be assigned
  // to this record.
  bool conform(const RecordDescRep& other) const;

  // Test if this description equals another one.
  // It is equal if the number of fields is equal and all field names in
  // this description occur in the other too. The order of the fields
  // is not important.
  // <br>The flag equalDataTypes is set to true if the data types
  // of all fields match.
  // <br>Use function operator== if order and types are important,
  // but names are not.
  bool isEqual(const RecordDescRep& other, bool& equalDataTypes) const;

  // Test if this description is a subset of another one.
  // It is similar to isEqual above.
  bool isSubset(const RecordDescRep& other, bool& equalDataTypes) const;

  // Test if this description is a strict subset of another one, thus
  // if it is a subset and not equal.
  bool isStrictSubset(const RecordDescRep& other, bool& equalDataTypes) const;

  // Test if the set of field names in this and other record description
  // is disjoint (i.e. if they do not share names).
  bool isDisjoint(const RecordDescRep& other) const;

 protected:
  // Add a field name and its type.
  // It checks if the name is unique and it extends the various blocks
  // using increment_length.
  void addFieldName(const std::string& fieldName, DataType type);

  // Add a field from another Record description.
  // This is used by the merge functions.
  virtual void addRepField(const RecordDescRep& other, const std::string& newName, int whichField);

  // Add the field info. These are helper functions for the add functions
  // and can be used in derived classes too.
  // <group>
  void addFieldAny(DataType scalarOrArrayType);
  void addFieldArray(DataType scalarOrArrayType, const IPosition& shape);
  // </group>

  // Set the shape (for a derived class).
  void setShape(const IPosition& shape, int whichField);

  // Helper functions
  // <group>
  virtual void increment_length();
  void copy_other(const RecordDescRep& other);
  // </group>

 private:
  // Test if all fields are part of the other description.
  // The flag equalDataTypes is set to true if the data types of the
  // fields in both descriptions are the same.
  bool allExist(const RecordDescRep&, bool& equalDataTypes) const;

  // Number of fields in the description.
  unsigned int n_p;
  // The DataType of each field.
  Block<int> types_p;
  // The name of each field.
  Block<std::string> names_p;
  // The description of the subrecords. Null if the field is not a subrecord.
  // This isn't the most efficient representation. If this is ever an issue
  // we could calculate these, or store them in one Block, or implement
  // copy-on-write semantics.
  Block<RecordDesc*> sub_records_p;
  // The shape of the field [1] for scalars and sub-records.
  Block<IPosition> shapes_p;
  // true if the corresponding field is an array.
  Block<bool> is_array_p;
  // Table description name for table fields.
  Block<std::string> tableDescNames_p;
  // Comments for each field.
  Block<std::string> comments_p;
  // Mapping of field name to field number.
  std::map<std::string, int> name_map_p;
};

inline unsigned int RecordDescRep::nfields() const { return n_p; }

inline DataType RecordDescRep::type(int whichField) const { return DataType(types_p[whichField]); }

inline const std::string& RecordDescRep::name(int whichField) const { return names_p[whichField]; }

inline const IPosition& RecordDescRep::shape(int whichField) const { return shapes_p[whichField]; }

inline bool RecordDescRep::isArray(int whichField) const { return is_array_p[whichField]; }

inline bool RecordDescRep::isScalar(int whichField) const {
  return isScalarFun(DataType(types_p[whichField]));
}

inline bool RecordDescRep::isSubRecord(int whichField) const {
  return (types_p[whichField] == TpRecord);
}

inline bool RecordDescRep::isTable(int whichField) const {
  return (types_p[whichField] == TpTable);
}

inline const RecordDesc& RecordDescRep::subRecord(int whichField) const {
  // # The cast to non-const is completely safe.
  return ((RecordDescRep*)this)->subRecord(whichField);
}

inline const std::string& RecordDescRep::tableDescName(int whichField) const {
  return tableDescNames_p[whichField];
}

}  // namespace casacore

#endif
