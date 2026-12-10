// # ImageAttrGroupHDF5.cc: Attribute group for a HDF5 image
// # Copyright (C) 2012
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

// # Includes
#include <casacore/images/Images/ImageAttrGroupHDF5.h>
#include <casacore/casa/BasicSL/String.h>
#include <casacore/casa/HDF5/HDF5Group.h>
#include <casacore/casa/HDF5/HDF5Record.h>
#include <casacore/casa/Exceptions/Error.h>
#include <iomanip>
#include <string>

namespace casacore {

ImageAttrGroupHDF5::ImageAttrGroupHDF5(const HDF5Group& image, const std::string& attrName,
                                       bool isWritable)
    : itsChanged(false), itsCanWrite(isWritable) {
  itsRecord = HDF5Record::readRecord(image, attrName);
}

ImageAttrGroupHDF5::~ImageAttrGroupHDF5() {}

void ImageAttrGroupHDF5::flush(HDF5Group& image, const std::string& attrName) {
  if (itsChanged) {
    HDF5Record::writeRecord(image, attrName, itsRecord);
    itsChanged = false;
  }
}

unsigned int ImageAttrGroupHDF5::nrows() const { return itsRecord.nfields(); }

bool ImageAttrGroupHDF5::hasAttr(const std::string& attrName) const {
  if (itsRecord.empty()) {
    return false;
  }
  return itsRecord.subRecord(0).isDefined(attrName);
}

Vector<std::string> ImageAttrGroupHDF5::attrNames() const {
  if (itsRecord.empty()) {
    return Vector<std::string>();
  }
  const Record& subRecord = itsRecord.subRecord(0);
  Vector<std::string> names(subRecord.size());
  unsigned int nr = 0;
  for (unsigned int i = 0; i < names.size(); ++i) {
    // Only names not ending in _UNIT or _MEASINFO
    std::string name = subRecord.name(i);
    if (!((name.size() >= 5 && name.substr(name.size() - 5) == "_UNIT") ||
          (name.size() >= 9 && name.substr(name.size() - 9) == "_MEASINFO"))) {
      names[nr++] = subRecord.name(i);
    }
  }
  names.resize(nr, true);
  return names;
}

DataType ImageAttrGroupHDF5::dataType(const std::string& attrName) const {
  if (itsRecord.empty()) {
    return TpOther;
  }
  const Record& subRecord = itsRecord.subRecord(0);
  if (subRecord.isDefined(attrName)) {
    return subRecord.dataType(attrName);
  }
  return TpOther;
}

ValueHolder ImageAttrGroupHDF5::getData(const std::string& attrName, unsigned int rownr) {
  if (rownr >= itsRecord.nfields()) {
    throw AipsError("ImageAttrGroupHDF5: rownr " + ValueToString(rownr) + " does not exist");
  }
  const Record& subRecord = itsRecord.subRecord(rownr);
  return subRecord.asValueHolder(attrName);
}

Record ImageAttrGroupHDF5::getDataRow(unsigned int rownr) {
  if (rownr >= itsRecord.nfields()) {
    throw AipsError("ImageAttrGroupHDF5: rownr " + ValueToString(rownr) + " does not exist");
  }
  return itsRecord.subRecord(rownr);
}

Vector<std::string> ImageAttrGroupHDF5::getUnit(const std::string& attrName) {
  if (!itsRecord.empty()) {
    const Record& subRecord = itsRecord.subRecord(0);
    if (subRecord.isDefined(attrName + "_UNIT")) {
      return subRecord.asArrayString(attrName + "_UNIT");
    }
  }
  return Vector<std::string>();
}

Vector<std::string> ImageAttrGroupHDF5::getMeasInfo(const std::string& attrName) {
  if (!itsRecord.empty()) {
    const Record& subRecord = itsRecord.subRecord(0);
    if (subRecord.isDefined(attrName + "_MEASINFO")) {
      return subRecord.asArrayString(attrName + "_MEASINFO");
    }
  }
  return Vector<std::string>();
}

void ImageAttrGroupHDF5::putData(const std::string& attrName, unsigned int rownr,
                                 const ValueHolder& data, const Vector<std::string>& units,
                                 const Vector<std::string>& measInfo) {
  if (!itsCanWrite) {
    throw AipsError("ImageAttrGroupHDF5: attribute data cannot be written");
  }
  checkRows(attrName, rownr);
  Record& subRecord = itsRecord.rwSubRecord(rownr);
  subRecord.defineFromValueHolder(attrName, data);
  if (!units.empty()) {
    subRecord.define(attrName + "_UNIT", units);
  }
  if (!measInfo.empty()) {
    AlwaysAssert(measInfo.size() == 2, AipsError);
    subRecord.define(attrName + "_MEASINFO", measInfo);
  }
  itsChanged = true;
}

std::string makeRowName(unsigned int rownr) {
  std::ostringstream ostr;
  ostr << std::setfill('0') << std::setw(5) << rownr;
  return ostr.str();
}

void ImageAttrGroupHDF5::checkRows(const std::string& attrName, unsigned int rownr) {
  unsigned int nrow = itsRecord.nfields();
  // A new row can only be added right after the last row.
  if (rownr > nrow) {
    throw AipsError("ImageAttrGroupHDF5: row " + ValueToString(rownr) + " of attribute " +
                    attrName + " cannot be added; beyond current #rows " + ValueToString(nrow));
  }
  if (rownr == nrow) {
    itsRecord.defineRecord(makeRowName(rownr), Record());
  }
}

}  // namespace casacore
