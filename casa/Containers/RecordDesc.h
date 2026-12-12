// # RecordDesc.h: Description of the fields in a record object
// # Copyright (C) 1995,1996,1998,2000,2001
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

#ifndef CASA_RECORDDESC_H
#define CASA_RECORDDESC_H

// # Includes
#include <casacore/casa/aips.h>
#include <casacore/casa/Containers/RecordDescRep.h>
#include <casacore/casa/Containers/RecordInterface.h>
#include <casacore/casa/Utilities/COWPtr.h>
#include <casacore/casa/iosfwd.h>

#include <string>

namespace casacore {  // # NAMESPACE CASACORE - BEGIN

// # Forward Declarations
class AipsIO;

// <summary>
// Description of the fields in a record object
// </summary>

// <use visibility=export>
// <reviewed reviewer="Mark Wieringa" date="1996/04/15" tests="tRecordDesc">
// </reviewed>

// <prerequisite>
//   <li> <linkto group="DataType.h#DataType">DataType</linkto>
//   <li> <linkto class="Record">Record</linkto>
// </prerequisite>
//
// <etymology>
// RecordStructure would perhaps have been the clearest possible name. However
// it was decided to name it ``RecordDesc'' to use a compatible naming
// convention with other classes in the system, such as TableDesc. This class
// <em>Desc</em>ribes the structure of a Record.
// </etymology>
//
// <synopsis>
// RecordDesc describes the structure of <linkto class="Record">Record</linkto>
// objects. A Record consists of a number of fields. A RecordDesc describes
// those fields by assigning to each one:
// <ul>
//    <li> A name for the field.
//    <li> A type from the <linkto group="DataType.h#DataType">DataType</linkto>
//         enum.
//    <li> A shape if the field is an array.
//    <li> A RecordDesc if the field is itself a Record (the Record is an
//         hierarchical structure).
// </ul>
// Only one field with a given name is allowed (although fields in subrecords
// may have the same name as a field in a parent or child Record).
//
// Field indices are zero relative, i.e. they range from 0 to
// <src>nfields()-1</src>.
// </synopsis>
//
// <example>
// See the example in the description of the
// <linkto class="Record:example1">Record</linkto> class.
// </example>
//
// <motivation>
// It is useful to be able to create many new objects with the same structure
// as some other, without necessarily cloning it by copying all the values.
// A ``Description'' type is necessary to do this (e.g., shape for an Array).
// </motivation>
//
//
// <todo asof="1995/06/01">
//   <li> Should the strategy wrt. field names be changed (not used in
//        field description equality, must be unique at a given level?).
//   <li> Perhaps we should be able to more conveniently change the description
//        of an existing field.
// </todo>

class RecordDesc {
 public:
  // Writes/reads the RecordDesc to/from an output stream.
  // <group name=io>
  friend ostream& operator<<(ostream& os, const RecordDesc& desc);
  friend AipsIO& operator<<(AipsIO& os, const RecordDesc& desc);
  friend AipsIO& operator>>(AipsIO& os, RecordDesc& desc);
  // </group>

  // Create a description with no fields.
  RecordDesc();

  // Create a description which is a copy of other.
  RecordDesc(const RecordDesc& other);

  // Replace this description with other.
  RecordDesc& operator=(const RecordDesc& other);

  ~RecordDesc();

  // Add scalar, array, sub-record, or table field.
  // If of array type, the shape is set to [-1], which indicates a
  // variable sized array.
  // If of sub-record type, the sub-record is free format.
  // Returns the number of fields in the description.
  unsigned int addField(const std::string& fieldName, DataType dataType);

  // Add an array field of the indicated type. The DataType is promoted
  // from a scalar type to an array type if necessary, e.g.,
  // <src>TpInt ->TpArrayInt</src>.  Returns the number of fields in
  // the description.
  // A shape of [-1] indicates a variable shape.
  unsigned int addField(const std::string& fieldName, DataType scalarOrArrayType,
                        const IPosition& shape);

  // Add a Record field to the description. This allows hierarchical
  // descriptions to be developed. Returns the number of fields in the
  // description.
  unsigned int addField(const std::string& fieldName, const RecordDesc& subDesc);

  // Add a Table field to the description. The Table description has the
  // given name. Returns the number of fields in the description.
  // <br>
  // When a table is put in a record field, it is checked if the name
  // of its description matches this name. If this name is empty, it
  // matches any table description.
  // <note role=warning>
  // Note that not all record types are able to instantiate a table field.
  // E.g. <linkto class=TableRecord>TableRecord</linkto> can instantiate
  // it, while <linkto class=Record>Record</linkto> cannot and throws an
  // exception when a record description containing a table field is used.
  // </note>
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
  unsigned int mergeField(
      const RecordDesc& other, int whichFieldFromOther,
      RecordInterface::DuplicatesFlag DuplicateAction = RecordInterface::ThrowOnDuplicates);

  // Add all the fields from another RecordDesc to the current objects.
  // It returns the new number of fields.
  unsigned int merge(const RecordDesc& other, RecordInterface::DuplicatesFlag DuplicateAction =
                                                  RecordInterface::ThrowOnDuplicates);

  // Remove the given field from the description.
  // It returns the new number of fields.
  unsigned int removeField(int whichField);

  // Rename the given field.
  void renameField(const std::string& newName, int whichField);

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

  // What is the name of the table description.
  // Returns an empty string when the field is no table.
  const std::string& tableDescName(int whichField) const;

  // If whichField is a sub-record return its description.
  // Otherwise an exception is thrown.
  // The non-const version is named differently to prevent accidental
  // use of the non-const version.
  // <group>
  const RecordDesc& subRecord(int whichField) const;
  RecordDesc& rwSubRecord(int whichField);
  // </group>

  // This and other compare equal if the field types and shapes are identical
  // (recursively if there are described sub-records).
  // The field names are not used.
  // <br>Use function isEqual if names are important, but order is not.
  // <group>
  bool operator==(const RecordDesc& other) const;
  bool operator!=(const RecordDesc& other) const;
  // </group>

  // Test if this description conforms the other.
  // It is NOT doing it recursively, thus is does not check if
  // sub-records are conforming.
  // <br>This is used by Record, to see if another record can be assigned
  // to this record.
  bool conform(const RecordDesc& other) const;

  // Test if this description equals another one.
  // It is equal if the number of fields is equal and all field names in
  // this description occur in the other too. The order of the fields
  // is not important.
  // <br>The flag equalDataTypes is set to true if the data types
  // of all fields match.
  // <br>Use function operator== if order and types are important,
  // but names are not.
  bool isEqual(const RecordDesc& other, bool& equalDataTypes) const;

  // Test if this description is a subset of another one.
  // It is similar to isEqual above.
  bool isSubset(const RecordDesc& other, bool& equalDataTypes) const;

  // Test if this description is a strict subset of another one, thus
  // if it is a subset and not equal.
  bool isStrictSubset(const RecordDesc& other, bool& equalDataTypes) const;

  // Test if this description is a superset of another one.
  bool isSuperset(const RecordDesc& other, bool& equalDataTypes) const;

  // Test if this description is a strict superset of another one, thus
  // if it is a superset and not equal.
  bool isStrictSuperset(const RecordDesc& other, bool& equalDataTypes) const;

  // Test if the set of field names in this and other record description
  // is disjoint (i.e. if they do not share names).
  bool isDisjoint(const RecordDesc& other) const;

 private:
  // Writes/reads the RecordDesc to/from an output stream.
  // <group>
  ostream& put(ostream& os) const;
  AipsIO& put(AipsIO& os) const;
  AipsIO& get(AipsIO& os);
  // </group>

  // Use a copy-on-write pointer to the RecordDescRep.
  COWPtr<RecordDescRep> desc_p;
};

inline RecordDesc::RecordDesc() : desc_p(new RecordDescRep) {}

inline RecordDesc::RecordDesc(const RecordDesc& other) : desc_p(other.desc_p) {}

inline RecordDesc& RecordDesc::operator=(const RecordDesc& other) {
  if (this != &other) {
    desc_p = other.desc_p;
  }
  return *this;
}

inline RecordDesc::~RecordDesc() {}

inline unsigned int RecordDesc::addField(const std::string& fieldName, DataType dataType) {
  return desc_p.rwRef().addField(fieldName, dataType);
}

inline unsigned int RecordDesc::addField(const std::string& fieldName, DataType scalarOrArrayType,
                                         const IPosition& shape) {
  return desc_p.rwRef().addArray(fieldName, scalarOrArrayType, shape);
}

inline unsigned int RecordDesc::addField(const std::string& fieldName, const RecordDesc& subDesc) {
  return desc_p.rwRef().addRecord(fieldName, subDesc);
}

inline unsigned int RecordDesc::addTable(const std::string& fieldName,
                                         const std::string& tableDescName) {
  return desc_p.rwRef().addTable(fieldName, tableDescName);
}

inline const std::string& RecordDesc::comment(int whichField) const {
  return desc_p.ref().comment(whichField);
}

inline void RecordDesc::setComment(int whichField, const std::string& comment) {
  desc_p.rwRef().setComment(whichField, comment);
}

inline void RecordDesc::setShape(int whichField, const IPosition& shape) {
  desc_p.rwRef().setShape(whichField, shape);
}

inline unsigned int RecordDesc::mergeField(const RecordDesc& other, int whichFieldFromOther,
                                           RecordInterface::DuplicatesFlag duplicateAction) {
  return desc_p.rwRef().mergeField(other.desc_p.ref(), whichFieldFromOther, duplicateAction);
}

inline unsigned int RecordDesc::merge(const RecordDesc& other,
                                      RecordInterface::DuplicatesFlag duplicateAction) {
  return desc_p.rwRef().merge(other.desc_p.ref(), duplicateAction);
}

inline unsigned int RecordDesc::removeField(int whichField) {
  return desc_p.rwRef().removeField(whichField);
}

inline void RecordDesc::renameField(const std::string& newName, int whichField) {
  desc_p.rwRef().renameField(newName, whichField);
}

inline int RecordDesc::fieldNumber(const std::string& fieldName) const {
  return desc_p.ref().fieldNumber(fieldName);
}

inline unsigned int RecordDesc::nfields() const { return desc_p.ref().nfields(); }

inline DataType RecordDesc::type(int whichField) const { return desc_p.ref().type(whichField); }

inline std::string RecordDesc::uniqueName(const std::string& name) const {
  return desc_p.ref().uniqueName(name);
}

inline std::string RecordDesc::makeName(int whichField) const {
  return desc_p.ref().makeName(whichField);
}

inline const std::string& RecordDesc::name(int whichField) const {
  return desc_p.ref().name(whichField);
}

inline bool RecordDesc::isArray(int whichField) const { return desc_p.ref().isArray(whichField); }

inline bool RecordDesc::isScalar(int whichField) const { return desc_p.ref().isScalar(whichField); }

inline bool RecordDesc::isSubRecord(int whichField) const {
  return desc_p.ref().isSubRecord(whichField);
}

inline bool RecordDesc::isTable(int whichField) const { return desc_p.ref().isTable(whichField); }

inline const IPosition& RecordDesc::shape(int whichField) const {
  return desc_p.ref().shape(whichField);
}

inline const std::string& RecordDesc::tableDescName(int whichField) const {
  return desc_p.ref().tableDescName(whichField);
}

inline const RecordDesc& RecordDesc::subRecord(int whichField) const {
  return desc_p.ref().subRecord(whichField);
}

inline RecordDesc& RecordDesc::rwSubRecord(int whichField) {
  return desc_p.rwRef().subRecord(whichField);
}

inline bool RecordDesc::operator==(const RecordDesc& other) const {
  return desc_p.ref() == other.desc_p.ref();
}

inline bool RecordDesc::operator!=(const RecordDesc& other) const {
  return desc_p.ref() != other.desc_p.ref();
}
inline bool RecordDesc::conform(const RecordDesc& other) const {
  return desc_p.ref().conform(other.desc_p.ref());
}

inline bool RecordDesc::isEqual(const RecordDesc& other, bool& equalDataTypes) const {
  return desc_p.ref().isEqual(other.desc_p.ref(), equalDataTypes);
}
inline bool RecordDesc::isSubset(const RecordDesc& other, bool& equalDataTypes) const {
  return desc_p.ref().isSubset(other.desc_p.ref(), equalDataTypes);
}
inline bool RecordDesc::isStrictSubset(const RecordDesc& other, bool& equalDataTypes) const {
  return desc_p.ref().isStrictSubset(other.desc_p.ref(), equalDataTypes);
}
inline bool RecordDesc::isSuperset(const RecordDesc& other, bool& equalDataTypes) const {
  return other.desc_p.ref().isSubset(desc_p.ref(), equalDataTypes);
}
inline bool RecordDesc::isStrictSuperset(const RecordDesc& other, bool& equalDataTypes) const {
  return other.desc_p.ref().isStrictSubset(desc_p.ref(), equalDataTypes);
}
inline bool RecordDesc::isDisjoint(const RecordDesc& other) const {
  return desc_p.ref().isDisjoint(other.desc_p.ref());
}

inline ostream& operator<<(ostream& os, const RecordDesc& desc) { return desc.put(os); }
inline AipsIO& operator<<(AipsIO& os, const RecordDesc& desc) { return desc.put(os); }
inline AipsIO& operator>>(AipsIO& os, RecordDesc& desc) { return desc.get(os); }

}  // namespace casacore

#endif
