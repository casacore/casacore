// # DataManInfo.cc: Class with static functions to manipulate a datamanager info record
// # Copyright (C) 2001,2002,2003,2009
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
#include <casacore/tables/DataMan/DataManInfo.h>
#include <casacore/tables/DataMan/DataManAccessor.h>
#include <casacore/tables/Tables/Table.h>
#include <casacore/tables/Tables/TableDesc.h>
#include <casacore/tables/DataMan/DataManager.h>
#include <casacore/casa/Containers/Record.h>
#include <casacore/casa/Arrays/Vector.h>
#include <algorithm>
#include <map>
#include <ostream>
#include <set>
#include <string>

namespace casacore {  // # NAMESPACE CASACORE - BEGIN

void DataManInfo::removeHypercolumns(TableDesc& tabDesc) {
  tabDesc.adjustHypercolumns(std::map<std::string, std::string>());
}

void DataManInfo::adjustDesc(TableDesc& tdesc, const Record& dminfo) {
  // Find out the columns and data manager groups of the fields.
  std::map<std::string, std::string> dmTypeMap;
  std::map<std::string, std::string> dmGroupMap;
  for (unsigned int i = 0; i < dminfo.nfields(); i++) {
    const Record& sub = dminfo.asRecord(i);
    if (sub.isDefined("COLUMNS")) {
      std::string dmType = "";
      std::string dmGroup = "";
      if (sub.isDefined("TYPE")) {
        dmType = sub.asString("TYPE");
      }
      if (sub.isDefined("NAME")) {
        dmGroup = sub.asString("NAME");
      }
      Vector<std::string> cols = sub.asArrayString("COLUMNS");
      for (unsigned int j = 0; j < cols.nelements(); j++) {
        dmTypeMap.insert(std::make_pair(cols[j], dmType));
        dmGroupMap.insert(std::make_pair(cols[j], dmGroup));
      }
    }
  }
  // Exit if no columns in dminfo.
  if (dmTypeMap.empty()) {
    return;
  }
  // Change data manager type and group as needed.
  for (unsigned int i = 0; i < tdesc.ncolumn(); i++) {
    ColumnDesc& cdesc = tdesc.rwColumnDesc(i);
    const std::string& name = cdesc.name();
    std::map<std::string, std::string>::iterator iter1 = dmTypeMap.find(name);
    if (iter1 != dmTypeMap.end()) {
      std::string v = iter1->second;
      if (!v.empty()) {
        cdesc.dataManagerType() = v;
      }
    }
    std::map<std::string, std::string>::iterator iter2 = dmGroupMap.find(name);
    if (iter2 != dmTypeMap.end()) {
      std::string v = iter2->second;
      if (!v.empty()) {
        cdesc.dataManagerGroup() = v;
      }
    }
  }
  // Remove hypercolumn definitions which are different from
  // data manager group in the column descriptions.
  Vector<std::string> hcNames = tdesc.hypercolumnNames();
  for (unsigned int i = 0; i < hcNames.nelements(); i++) {
    Vector<std::string> dataNames, coordNames, idNames;
    tdesc.hypercolumnDesc(hcNames[i], dataNames, coordNames, idNames);
    bool same = true;
    for (unsigned int j = 0; j < dataNames.nelements(); j++) {
      const ColumnDesc& cdesc = tdesc[dataNames[j]];
      if (cdesc.dataManagerGroup() != hcNames[i]) {
        same = false;
        break;
      }
    }
    if (same) {
      for (unsigned int j = 0; j < coordNames.nelements(); j++) {
        const ColumnDesc& cdesc = tdesc[dataNames[j]];
        if (cdesc.dataManagerGroup() != hcNames[i]) {
          same = false;
          break;
        }
      }
    }
    if (same) {
      for (unsigned int j = 0; j < idNames.nelements(); j++) {
        const ColumnDesc& cdesc = tdesc[dataNames[j]];
        if (cdesc.dataManagerGroup() != hcNames[i]) {
          same = false;
          break;
        }
      }
    }
    if (!same) {
      tdesc.removeHypercolumnDesc(hcNames[i]);
    }
  }
}

void DataManInfo::adjustTSM(TableDesc& tabDesc, Record& dminfo) {
  Vector<std::string> dataNames, coordNames, idNames;
  // Keep track of hypercolumns to be changed.
  Vector<std::string> hcChange;
  unsigned int nrhc = 0;
  // Loop through all hypercolumn descriptions.
  Vector<std::string> hcNames = tabDesc.hypercolumnNames();
  for (unsigned int i = 0; i < hcNames.nelements(); i++) {
    // Find the hypercolumn in the dminfo.
    // If found, adjust if needed.
    for (unsigned int j = 0; j < dminfo.nfields(); j++) {
      const Record& rec = dminfo.subRecord(j);
      if (rec.asString("NAME") == hcNames(i)) {
        if (rec.asString("TYPE") == "TiledDataStMan") {
          // Replace TiledDataStMan by TiledShapeStMan.
          Record& rwrec = dminfo.rwSubRecord(j);
          rwrec.define("TYPE", "TiledShapeStMan");
          // Get hypercolumn description.
          tabDesc.hypercolumnDesc(hcNames(i), dataNames, coordNames, idNames);
          unsigned int nrid = idNames.nelements();
          if (nrid > 0) {
            // The hypercolumn definition contains ID columns, so it
            // has to be changed later in the TableDesc.
            hcChange.resize(nrhc + 1, true);
            hcChange(nrhc++) = hcNames(i);
            // Keep the dminfo columns which are not an ID column.
            Vector<std::string> colNames = rec.asArrayString("COLUMNS");
            Vector<std::string> colsout(colNames.nelements());
            unsigned int nrout = 0;
            for (unsigned int k = 0; k < colNames.nelements(); k++) {
              bool found = false;
              for (unsigned int k1 = 0; k1 < idNames.nelements(); k1++) {
                if (colNames(k) == idNames(k1)) {
                  found = true;
                  break;
                }
              }
              if (!found) {
                colsout(nrout++) = colNames(k);
              }
            }
            colsout.resize(nrout, true);
            rwrec.define("COLUMNS", colsout);
          }
        }
        break;
      }
    }
  }
  if (nrhc > 0) {
    tabDesc.removeIDhypercolumns(hcChange);
  }
}

Record DataManInfo::adjustStMan(const Record& dminfo, const std::string& dmType, bool replaceMSM) {
  Record newdm;
  for (unsigned int j = 0; j < dminfo.nfields(); j++) {
    Record rec = dminfo.subRecord(j);
    // Get the data manager name and create an object for it.
    std::string exName = rec.asString("NAME");
    std::string exType = rec.asString("TYPE");
    DataManager* dmptr = DataManager::getCtor(exType)(exName, Record());
    if ((dmptr->isStorageManager() && !(dmptr->canAddRow() || dmptr->isRegular())) ||
        (replaceMSM && exType == "MemoryStMan")) {
      // A non-writable storage manager; use given storage manager instead.
      rec.define("TYPE", dmType);
      rec.define("NAME", exName);
    }
    delete dmptr;
    newdm.defineRecord(j, rec);
  }
  return newdm;
}

void DataManInfo::mergeInfo(Record& dminfo1, const Record& dminfo2) {
  // See for each new data manager what to do.
  for (unsigned int i2 = 0; i2 < dminfo2.nfields(); ++i2) {
    Record dm2 = dminfo2.subRecord(i2);
    std::string type2(dm2.isDefined("TYPE") ? dm2.asString("TYPE") : std::string());
    std::string name2(dm2.isDefined("NAME") ? dm2.asString("NAME") : std::string());
    // Add the data manager to the first, but overwrite if already there.
    unsigned int dmindex1 = dminfo1.nfields();
    for (unsigned int i1 = 0; i1 < dminfo1.nfields(); ++i1) {
      const Record& dm1 = dminfo1.subRecord(i1);
      // An empty or undefined type/name means use the other.
      std::string type1(dm1.isDefined("TYPE") ? dm1.asString("TYPE") : std::string());
      std::string name1(dm1.isDefined("NAME") ? dm1.asString("NAME") : std::string());
      if (type1.empty()) {
        type1 = type2;
      } else if (type2.empty()) {
        type2 = type1;
      }
      if (name1.empty()) {
        name1 = name2;
      } else if (name2.empty()) {
        name2 = name1;
      }
      if (type1 == type2 && name1 == name2) {
        dmindex1 = i1;
        // Use the old specs if undefined in new one.
        if (!dm2.isDefined("SPEC") && dm1.isDefined("SPEC")) {
          dm2.defineRecord("SPEC", dm1.subRecord("SPEC"));
        }
        mergeColumns(dminfo1, dmindex1, dm2);
        break;
      }
    }
    // Define the new dm
    dminfo1.defineRecord(dmindex1, dm2);
  }
}

void DataManInfo::mergeColumns(Record& dminfo, unsigned int dmindex, Record& dm) {
  // Get the columns given in the new dm.
  Vector<std::string> cols;
  if (dm.isDefined("COLUMNS")) {
    cols.reference(dm.asArrayString("COLUMNS"));
  }
  if (!cols.empty()) {
    // Iterate over all dm-s to find the ones containing columns of the new dm.
    for (unsigned int i = 0; i < dminfo.nfields(); ++i) {
      Record dm2 = dminfo.subRecord(i);
      if (dm2.isDefined("COLUMNS")) {
        Vector<std::string> cols2(dm2.asArrayString("COLUMNS"));
        if (!cols2.empty()) {
          std::vector<std::string> colsnew;
          // Keep columns not equal to a column in the new dm.
          for (auto col2 : cols2) {
            if (std::find(cols.begin(), cols.end(), col2) == cols.end()) {
              colsnew.push_back(col2);
            }
          }
          if (i != dmindex) {
            // dm is not the new one, so update the COLUMNS in it (if changed).
            if (colsnew.size() != cols2.size()) {
              dm2.define("COLUMNS", Vector<std::string>(colsnew));
              dminfo.defineRecord(i, dm2);
            }
          } else {
            // dm is the new one. So add its columns and redefine them.
            colsnew.insert(colsnew.end(), cols.begin(), cols.end());
            dm.define("COLUMNS", Vector<std::string>(colsnew));
          }
        }
      }
    }
  }
}

Record DataManInfo::finalizeMerge(const TableDesc& desc, const Record& dminfo) {
  // Make a map of the data managers in the dminfo record, so possible
  // specifications can be used.
  // Also make a map of column to dminfo index.
  std::map<std::pair<std::string, std::string>, unsigned int> dmMap;
  std::map<std::string, unsigned int> colMap;
  for (unsigned int i = 0; i < dminfo.nfields(); ++i) {
    const Record& dm = dminfo.subRecord(i);
    std::string type;
    if (dm.isDefined("TYPE")) {
      type = dm.asString("TYPE");
    }
    if (!type.empty()) {
      std::string name;
      if (dm.isDefined("NAME")) {
        name = dm.asString("NAME");
      }
      dmMap[std::make_pair(type, name)] = i;
      if (dm.isDefined("COLUMNS")) {
        Vector<std::string> cols(dm.asArrayString("COLUMNS"));
        for (auto col : cols) {
          colMap[col] = i;
        }
      }
    }
  }
  // Find out which columns share the same data manager by making a map
  // of data manager type/name to columns in the Table Description.
  std::map<std::pair<std::string, std::string>, std::vector<std::string>> descMap;
  for (unsigned int i = 0; i < desc.ncolumn(); ++i) {
    const ColumnDesc& cd = desc[i];
    // Take the data manager type and name from dminfo if defined there.
    // Use type StandardStMan if none is given.
    std::string type = cd.dataManagerType();
    std::string name = cd.dataManagerGroup();
    auto iter = colMap.find(cd.name());
    if (iter != colMap.end()) {
      // The column is defined in dminfo; get name and type.
      const Record& dm = dminfo.subRecord(iter->second);
      if (dm.isDefined("TYPE")) {
        type = dm.asString("TYPE");
      }
      if (dm.isDefined("NAME")) {
        name = dm.asString("NAME");
      }
    }
    if (type.empty()) {
      type = "StandardStMan";
    }
    // Add the column to the vector.
    descMap[std::make_pair(type, name)].push_back(cd.name());
  }
  // Create a dminfo entry for each column set found above.
  // Use dm parameters if found.
  Record newdm;
  for (auto desc : descMap) {
    std::string type = desc.first.first;
    std::string name = desc.first.second;
    Record dm;
    // Try to find this type/name in the dminfo map to copy its specs.
    // Define the columns.
    auto iter = dmMap.find(std::make_pair(type, name));
    if (iter != dmMap.end()) {
      dm = dminfo.subRecord(iter->second);
    }
    dm.define("COLUMNS", Vector<std::string>(desc.second));
    // Use the first column name one for a dm entry without a name.
    if (name.empty()) {
      name = desc.second[0];
    }
    // Ensure the name is unique.
    dm.define("TYPE", type);
    dm.define("NAME", uniqueName(newdm, name));
    // Add the the overall dminfo record.
    newdm.defineRecord(newdm.size(), dm);
  }
  return newdm;
}

void DataManInfo::makeUniqueNames(Record& dminfo) {
  // Ensure that data manager names are unique by adding a suffix if needed.
  // First set empty names to the name of the first column.
  for (unsigned int i = 0; i < dminfo.nfields(); ++i) {
    Record& dm = dminfo.rwSubRecord(i);
    std::string origName(dm.isDefined("NAME") ? dm.asString("NAME") : std::string());
    std::string name(origName);
    if (name.empty()) {
      name = "DM";  // use default DM in case no columns are defined
      if (dm.isDefined("COLUMNS")) {
        Vector<std::string> cols(dm.asArrayString("COLUMNS"));
        if (!cols.empty()) {
          name = cols[0];
        }
      }
      dm.define("NAME", name);
    }
  }
  // Now make the names unique if needed.
  // The first instance is kept as is, others get suffix _1, _2, etc.
  std::set<std::string> firstNames;
  for (unsigned int i = 0; i < dminfo.nfields(); ++i) {
    Record& dm = dminfo.rwSubRecord(i);
    std::string name = dm.asString("NAME");
    // The first instance of this name is kept as is.
    auto result = firstNames.insert(name);
    if (!result.second) {
      // Not first instance of name; make it unique by adding the suffix.
      std::string newName = uniqueName(dminfo, name, i);
      dm.define("NAME", newName);
    }
  }
}

std::string DataManInfo::uniqueName(const Record& dminfo, const std::string& name,
                                    int excludeField) {
  std::string newName = name;
  unsigned int suffix = 0;
  bool unique = false;
  while (!unique) {
    unique = true;
    for (unsigned int i = 0; i < dminfo.nfields(); ++i) {
      if (int(i) != excludeField) {
        const Record& dm = dminfo.subRecord(i);
        if (dm.isDefined("NAME") && dm.asString("NAME") == newName) {
          // Not unique, so add increased suffix and try again.
          newName = name + '_' + std::to_string(++suffix);
          unique = false;
          break;
        }
      }
    }
  }
  return newName;
}

void DataManInfo::adaptNames(Record& dminfo, const Table& tab) {
  Record dmtab = tab.dataManagerInfo();
  for (unsigned int i = 0; i < dminfo.nfields(); ++i) {
    Record& subinfo = dminfo.rwSubRecord(i);
    if (subinfo.isDefined("NAME") && subinfo.isDefined("COLUMNS")) {
      Vector<std::string> cols(subinfo.asArrayString("COLUMNS"));
      if (!cols.empty()) {
        std::string name = subinfo.asString(i);
        for (unsigned int j = 0; j < dmtab.nfields(); ++j) {
          const Record& subtab = dmtab.subRecord(j);
          if (subtab.isDefined("NAME") && subtab.asString("NAME") == name) {
            // Add column name to DM name to make it unique.
            subinfo.define("NAME", name + '_' + cols[0]);
          }
        }
      }
    }
  }
}

Vector<std::string> DataManInfo::removeDminfoColumns(Record& dminfo,
                                                     const Vector<std::string>& columns,
                                                     const std::string& keepType) {
  Record newdm;
  // Find the given columns and remove them.
  // Keep track which columns are removed.
  Vector<std::string> remCols(columns.size());
  unsigned int ncols = 0;
  unsigned int newdm_index = 0;
  for (unsigned int dminfo_index = 0; dminfo_index < dminfo.nfields(); dminfo_index++) {
    Record rec = dminfo.subRecord(dminfo_index);
    Vector<std::string> dmcols(rec.asArrayString("COLUMNS"));
    unsigned int ndmcol = dmcols.size();
    const std::string& dmtype = rec.asString("TYPE");
    if (keepType.empty() || dmtype.substr(0, keepType.size()) != keepType) {
      // This dmtype does not need to be kept, so columns can be removed.
      for (unsigned int columns_index = 0; columns_index < columns.size(); ++columns_index) {
        const std::string& col = columns[columns_index];
        for (unsigned int dmcol_index = 0; dmcol_index < ndmcol; ++dmcol_index) {
          if (col == dmcols[dmcol_index]) {
            // Column name matches, so remove it.
            // Add it to the vector of removed columns.
            remCols[ncols++] = col;
            --ndmcol;
            for (unsigned int i = dmcol_index; i < ndmcol; ++i) {
              dmcols[i] = dmcols[i + 1];
            }
          }
        }
      }
    }
    // Only use the dm if there are columns left.
    if (ndmcol > 0) {
      if (ndmcol != dmcols.size()) {
        dmcols.resize(ndmcol, true);
        rec.define("COLUMNS", dmcols);
      }
      newdm.defineRecord(newdm_index, rec);
      ++newdm_index;
    }
  }
  dminfo = newdm;
  remCols.resize(ncols, true);
  return remCols;
}

void DataManInfo::setTiledStMan(Record& dminfo, const Vector<std::string>& columns,
                                const std::string& dmType, const std::string& dmName,
                                const IPosition& defaultTileShape) {
  // Remove the columns.
  Vector<std::string> remCols(removeDminfoColumns(dminfo, columns, "Tiled"));
  // Add removed columns with a TiledStMan.
  if (remCols.size() > 0) {
    Record dm;
    dm.define("TYPE", dmType);
    dm.define("NAME", dmName);
    dm.define("COLUMNS", remCols);
    Record spec;
    spec.define("DEFAULTTILESHAPE", defaultTileShape.asVector());
    dm.defineRecord("SPEC", spec);
    dminfo.defineRecord(dminfo.nfields(), dm);
  }
}

void DataManInfo::showDataManStats(const Table& tab, std::ostream& os) {
  Record dmInfo = tab.dataManagerInfo();
  // Loop through all data managers.
  // Not all of them might have a name, so use the first column in
  // each of them to construct the Accessor object.
  for (unsigned int i = 0; i < dmInfo.nfields(); ++i) {
    std::string col = dmInfo.subRecord(i).asArrayString("COLUMNS").data()[0];
    RODataManAccessor acc(tab, col, true);
    os << "  Statistics for column " << col << " e.a.: ";
    int64_t pos = os.tellp();
    acc.showCacheStatistics(os);
    if (os.tellp() == pos) {
      // Nothing written, thus end the line.
      os << endl;
    }
  }
}

}  // namespace casacore
