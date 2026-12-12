// # RecordDescRep.cc: Description of the fields in a Record object
// # Copyright (C) 1996,1997,1998,2001,2002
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

#include <casacore/casa/Containers/RecordDescRep.h>
#include <casacore/casa/Containers/RecordDesc.h>
#include <casacore/casa/IO/AipsIO.h>
#include <casacore/casa/Exceptions/Error.h>
#include <casacore/casa/Utilities/Assert.h>

#include <casacore/casa/stdio.h>
#include <casacore/casa/iostream.h>

#include <string>

namespace casacore {  // # NAMESPACE CASACORE - BEGIN

RecordDescRep::RecordDescRep()
    : n_p(0),
      types_p(0),
      names_p(0),
      sub_records_p(0),
      shapes_p(0),
      is_array_p(0),
      tableDescNames_p(0),
      comments_p(0) {
  // Nothing
}

RecordDescRep::RecordDescRep(const RecordDescRep& other)
    : n_p(0),
      types_p(0),
      names_p(0),
      sub_records_p(0),
      shapes_p(0),
      is_array_p(0),
      tableDescNames_p(0),
      comments_p(0) {
  copy_other(other);
}

RecordDescRep& RecordDescRep::operator=(const RecordDescRep& other) {
  if (this != &other) {
    copy_other(other);
  }
  return *this;
}

RecordDescRep::~RecordDescRep() {
  for (unsigned int i = 0; i < n_p; i++) {
    if (sub_records_p[i]) {
      delete sub_records_p[i];
      sub_records_p[i] = nullptr;
    }
  }
}

void RecordDescRep::addFieldName(const std::string& fieldName, DataType type) {
  if (fieldNumber(fieldName) >= 0) {
    throw(AipsError("RecordDesc::addField() - field " + fieldName + " already has been defined"));
  }
  increment_length();
  unsigned int n = n_p - 1;
  types_p[n] = type;
  names_p[n] = fieldName;
  name_map_p.insert(std::make_pair(fieldName, n));
  sub_records_p[n] = nullptr;
  is_array_p[n] = false;
  shapes_p[n].resize(1);
  shapes_p[n] = IPosition(1, 1);
}

unsigned int RecordDescRep::addField(const std::string& fieldName, DataType type) {
  addFieldName(fieldName, type);
  if (type == TpRecord) {
    sub_records_p[n_p - 1] = new RecordDesc;
  } else if (type != TpTable) {
    addFieldAny(type);
  }
  return n_p;
}
void RecordDescRep::addFieldAny(DataType type) {
  unsigned int n = n_p - 1;
  switch (type) {
    case TpBool:
    case TpChar:
    case TpUChar:
    case TpShort:
    case TpUShort:
    case TpInt:
    case TpUInt:
    case TpInt64:
    case TpFloat:
    case TpDouble:
    case TpComplex:
    case TpDComplex:
    case TpString:
      break;
    case TpArrayBool:
    case TpArrayChar:
    case TpArrayUChar:
    case TpArrayShort:
    case TpArrayUShort:
    case TpArrayInt:
    case TpArrayUInt:
    case TpArrayInt64:
    case TpArrayFloat:
    case TpArrayDouble:
    case TpArrayComplex:
    case TpArrayDComplex:
    case TpArrayString:
      shapes_p[n] = IPosition(1, -1);
      is_array_p[n] = true;
      break;
    default:
      removeField(n);
      throw(
          AipsError("RecordDesc::addField(const String& fieldName, "
                    "DataType type) - unknown datatype"));
  }
}

unsigned int RecordDescRep::addArray(const std::string& fieldName, DataType type,
                                     const IPosition& shape) {
  addFieldName(fieldName, type);
  addFieldArray(type, shape);
  return n_p;
}
void RecordDescRep::addFieldArray(DataType type, const IPosition& shape) {
  unsigned int n = n_p - 1;
  shapes_p[n].resize(shape.nelements());
  shapes_p[n] = shape;
  is_array_p[n] = true;

  switch (type) {
    case TpBool:
    case TpArrayBool:
      types_p[n] = TpArrayBool;
      break;
    case TpChar:
    case TpArrayChar:
      types_p[n] = TpArrayChar;
      break;
    case TpUChar:
    case TpArrayUChar:
      types_p[n] = TpArrayUChar;
      break;
    case TpShort:
    case TpArrayShort:
      types_p[n] = TpArrayShort;
      break;
    case TpUShort:
    case TpArrayUShort:
      types_p[n] = TpArrayUShort;
      break;
    case TpInt:
    case TpArrayInt:
      types_p[n] = TpArrayInt;
      break;
    case TpUInt:
    case TpArrayUInt:
      types_p[n] = TpArrayUInt;
      break;
    case TpInt64:
    case TpArrayInt64:
      types_p[n] = TpArrayInt64;
      break;
    case TpFloat:
    case TpArrayFloat:
      types_p[n] = TpArrayFloat;
      break;
    case TpDouble:
    case TpArrayDouble:
      types_p[n] = TpArrayDouble;
      break;
    case TpComplex:
    case TpArrayComplex:
      types_p[n] = TpArrayComplex;
      break;
    case TpDComplex:
    case TpArrayDComplex:
      types_p[n] = TpArrayDComplex;
      break;
    case TpString:
    case TpArrayString:
      types_p[n] = TpArrayString;
      break;
    default:
      removeField(n);
      throw(
          AipsError("RecordDesc::addField(const String& fieldName, "
                    "DataType type) - unknown datatype (must be array"
                    "or ordinary scalar type)"));
  }
}

unsigned int RecordDescRep::addRecord(const std::string& fieldName, const RecordDesc& subDesc) {
  addFieldName(fieldName, TpRecord);
  sub_records_p[n_p - 1] = new RecordDesc(subDesc);
  AlwaysAssert(sub_records_p[n_p - 1] != nullptr, AipsError);
  return n_p;
}

unsigned int RecordDescRep::addTable(const std::string& fieldName,
                                     const std::string& tableDescName) {
  addFieldName(fieldName, TpTable);
  tableDescNames_p[n_p - 1] = tableDescName;
  return n_p;
}

const std::string& RecordDescRep::comment(int whichField) const {
  AlwaysAssert(whichField >= 0 && whichField < int(n_p), AipsError);
  return comments_p[whichField];
}

void RecordDescRep::setComment(int whichField, const std::string& comment) {
  AlwaysAssert(whichField >= 0 && whichField < int(n_p), AipsError);
  comments_p[whichField] = comment;
}

void RecordDescRep::setShape(int whichField, const IPosition& shape) {
  AlwaysAssert(whichField >= 0 && whichField < int(n_p), AipsError);
  AlwaysAssert(isArray(whichField), AipsError);
  shapes_p[whichField] = shape;
}

unsigned int RecordDescRep::mergeField(const RecordDescRep& other, int whichField,
                                       int duplicateAction) {
  AlwaysAssert(whichField >= 0 && whichField < int(other.nfields()), AipsError);
  std::string newName = other.name(whichField);
  int duplicateNumber = fieldNumber(newName);
  if (duplicateNumber >= 0) {
    switch (duplicateAction) {
      case RecordInterface::SkipDuplicates:
        return nfields();
      case RecordInterface::ThrowOnDuplicates:
        throw(AipsError("RecordDesc::mergeField - duplicate in other"));
      case RecordInterface::OverwriteDuplicates:
        removeField(duplicateNumber);  // We'll add it back below
        break;
      case RecordInterface::RenameDuplicates:
        newName = uniqueName(newName);
        break;
      default:
        AlwaysAssert((0), AipsError);  // NOTREACHED
    }
  }
  addRepField(other, newName, whichField);
  return nfields();
}

void RecordDescRep::addRepField(const RecordDescRep& other, const std::string& newName,
                                int whichField) {
  if (other.isScalar(whichField)) {
    addField(newName, other.type(whichField));
  } else if (other.isArray(whichField)) {
    addArray(newName, other.type(whichField), other.shape(whichField));
  } else if (other.isTable(whichField)) {
    addTable(newName, other.tableDescName(whichField));
  } else if (other.isSubRecord(whichField)) {
    addRecord(newName, other.subRecord(whichField));
  } else {
    AlwaysAssert(0, AipsError);  // NOTREACHED
  }
  comments_p[n_p - 1] = other.comment(whichField);
}

unsigned int RecordDescRep::merge(const RecordDescRep& other, int duplicateAction) {
  for (unsigned int i = 0; i < other.nfields(); i++) {
    mergeField(other, i, duplicateAction);
  }
  return nfields();
}

unsigned int RecordDescRep::removeField(int whichField) {
  AlwaysAssert(whichField >= 0 && whichField < int(n_p), AipsError);
  if (sub_records_p[whichField]) {
    delete sub_records_p[whichField];
    sub_records_p[whichField] = nullptr;
  }
  n_p--;
  // Remove the field from the name map.
  // Decrement the field number of all fields following it.
  name_map_p.erase(names_p[whichField]);
  for (auto& x : name_map_p) {
    if (x.second > whichField) {
      x.second -= 1;
    }
  }
  types_p.remove(whichField);
  names_p.remove(whichField);
  sub_records_p.remove(whichField);
  shapes_p.remove(whichField);
  is_array_p.remove(whichField);
  tableDescNames_p.remove(whichField);
  comments_p.remove(whichField);
  return n_p;
}

void RecordDescRep::renameField(const std::string& newName, int whichField) {
  AlwaysAssert(whichField >= 0 && whichField < int(n_p), AipsError);
  int inx = name_map_p[names_p[whichField]];
  name_map_p.erase(names_p[whichField]);
  name_map_p.insert(std::make_pair(newName, inx));
  names_p[whichField] = newName;
}

void RecordDescRep::setShape(const IPosition& shape, int whichField) {
  AlwaysAssert(whichField >= 0 && whichField < int(n_p), AipsError);
  shapes_p[whichField].resize(shape.nelements());
  shapes_p[whichField] = shape;
}

int RecordDescRep::fieldNumber(const std::string& fieldName) const {
  std::map<std::string, int>::const_iterator iter = name_map_p.find(fieldName);
  return (iter == name_map_p.end() ? -1 : iter->second);
}

std::string RecordDescRep::makeName(int whichField) const {
  char strc[13];
  snprintf(strc, sizeof(strc), "*%i", whichField + 1);
  return uniqueName(strc);
}

std::string RecordDescRep::uniqueName(const std::string& name) const {
  std::string newName = name;
  char strc[16];  // should be plenty large...
  int n = 0;
  while (fieldNumber(newName) >= 0) {
    ++n;
    snprintf(strc, sizeof(strc), "_%i", n);
    newName = name + strc;
  }
  return newName;
}

RecordDesc& RecordDescRep::subRecord(int whichField) {
  AlwaysAssert(isSubRecord(whichField), AipsError);
  return *sub_records_p[whichField];
}

bool RecordDescRep::conform(const RecordDescRep& other) const {
  if (this == &other) {
    return true;
  }
  unsigned int n = nfields();
  if (n != other.nfields()) {
    return false;
  }

  for (unsigned int i = 0; i < n; i++) {
    if (type(i) != other.type(i)) {
      return false;
    }
    if (!shapes_p[i].isEqual(other.shapes_p[i])) {
      return false;
    }
    if (tableDescNames_p[i] != tableDescNames_p[i]) {
      return false;
    }
    if (sub_records_p[i]) {
      if (!other.sub_records_p[i]) {
        return false;
      }
    }
  }
  return true;
}

bool RecordDescRep::operator==(const RecordDescRep& other) const {
  if (this == &other) {
    return true;
  }
  if (!conform(other)) {
    return false;
  }
  // Now check recursively if the sub-records conform.
  unsigned int n = nfields();
  for (unsigned int i = 0; i < n; i++) {
    if (sub_records_p[i]) {
      if (subRecord(i) != other.subRecord(i)) {
        return false;
      }
    }
  }
  return true;
}

bool RecordDescRep::operator!=(const RecordDescRep& other) const { return (!((*this) == other)); }

bool RecordDescRep::isEqual(const RecordDescRep& other, bool& equalDataTypes) const {
  equalDataTypes = false;
  if (nfields() != other.nfields()) {
    return false;
  }
  return allExist(other, equalDataTypes);
}

bool RecordDescRep::isSubset(const RecordDescRep& other, bool& equalDataTypes) const {
  equalDataTypes = false;
  if (nfields() > other.nfields()) {
    return false;
  }
  return allExist(other, equalDataTypes);
}

bool RecordDescRep::isStrictSubset(const RecordDescRep& other, bool& equalDataTypes) const {
  equalDataTypes = false;
  if (nfields() >= other.nfields()) {
    return false;
  }
  return allExist(other, equalDataTypes);
}

bool RecordDescRep::allExist(const RecordDescRep& other, bool& equalDataTypes) const {
  equalDataTypes = true;
  unsigned int n = nfields();
  for (unsigned int i = 0; i < n; i++) {
    int whichField = other.fieldNumber(names_p[i]);
    if (whichField < 0) {
      return false;  // name does not exist in other
    }
    if (type(i) != other.type(i)) {
      equalDataTypes = false;  // unequal data type
    }
  }
  return true;  // keyword names are equal
}

bool RecordDescRep::isDisjoint(const RecordDescRep& other) const {
  unsigned int n = nfields();
  for (unsigned int i = 0; i < n; i++) {
    if (other.fieldNumber(names_p[i]) >= 0) {
      return false;  // name exists in other
    }
  }
  return true;
}

void RecordDescRep::copy_other(const RecordDescRep& other) {
  unsigned int i;
  // First, we need to free up the storage of any extant sub records
  for (i = 0; i < n_p; i++) {
    if (sub_records_p[i]) {
      delete sub_records_p[i];
      sub_records_p[i] = nullptr;
    }
  }
  // Then copy
  n_p = other.n_p;
  types_p = other.types_p;
  names_p = other.names_p;
  name_map_p = other.name_map_p;
  shapes_p = other.shapes_p;
  is_array_p = other.is_array_p;
  tableDescNames_p = other.tableDescNames_p;
  comments_p = other.comments_p;
  sub_records_p = other.sub_records_p;
  // Now clone them. As an alternative, we could have used a counted pointer.
  for (i = 0; i < n_p; i++) {
    if (sub_records_p[i]) {
      sub_records_p[i] = new RecordDesc(*sub_records_p[i]);
      AlwaysAssert(sub_records_p[i] != nullptr, AipsError);
    }
  }
}

void RecordDescRep::increment_length() {
  n_p++;
  if (n_p > types_p.nelements()) {
    unsigned int newSize = 2 * n_p;
    types_p.resize(newSize);
    names_p.resize(newSize);
    shapes_p.resize(newSize);
    sub_records_p.resize(newSize);
    is_array_p.resize(newSize);
    tableDescNames_p.resize(newSize);
    comments_p.resize(newSize);
    // This is to shut up tools that note when you read an unset
    // value.
    IPosition scalarShape(1, 1);
    for (unsigned int i = n_p; i < types_p.nelements(); i++) {
      types_p[i] = 0;
      sub_records_p[i] = nullptr;
      is_array_p[i] = false;
      shapes_p[i].resize(scalarShape.nelements());
      shapes_p[i] = scalarShape;
      // names_p, etc. is already set since the default ctor is called
      // for all its elements when new String[] is called. The
      // joys of types with constructors vs. built-in types...
    }
  }
}

}  // namespace casacore
