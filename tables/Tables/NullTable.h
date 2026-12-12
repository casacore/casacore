// # NullTable.h: Class indicating a null Table object
// # Copyright (C) 2001,2002,2003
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

#ifndef TABLES_NULLTABLE_H
#define TABLES_NULLTABLE_H

// # Includes
#include <casacore/casa/aips.h>
#include <casacore/tables/Tables/BaseTable.h>
#include <casacore/tables/Tables/TableError.h>

#include <string>

namespace casacore {  // # NAMESPACE CASACORE - BEGIN

// <summary>
// Class indicating a null Table object
// </summary>

// <use visibility=local>

// <reviewed reviewer="UNKNOWN" date="before2004/08/25" tests="">
// </reviewed>

// <prerequisite>
// # Classes you should understand before using this one.
//   <li> <linkto class=BaseTable>BaseTable</linkto>
// </prerequisite>

// <etymology>
// NullTable represents a null table object, i.e. a Table object without
// an underlying table.
// </etymology>

// <synopsis>
// NullTable is used to represent a null table.
// The default Table constructor used to a create a null pointer
// which resulted in core dumps when the Table object was actually used.
// The NullTable object makes it possible to catch such cases
// and throw an appropriate exception.
// </synopsis>

class NullTable : public BaseTable {
 public:
  // Default constructor.
  NullTable();

  virtual ~NullTable();

  // Copy constructor is forbidden.
  NullTable(const NullTable&) = delete;

  // Assignment is forbidden.
  NullTable& operator=(const NullTable&) = delete;

  // The table is a null table.
  virtual bool isNull() const override;

  // All functions throw a "null table" exception.
  // <group>
  virtual void reopenRW() override;
  virtual bool asBigEndian() const override;
  virtual const StorageOption& storageOption() const override;
  virtual bool isMultiUsed(bool checkSubTable) const override;
  virtual const TableLock& lockOptions() const override;
  virtual void mergeLock(const TableLock& lockOptions) override;
  virtual bool hasLock(FileLocker::LockType) const override;
  virtual bool lock(FileLocker::LockType, unsigned int nattempts) override;
  virtual void unlock() override;
  virtual void flush(bool fsync, bool recursive) override;
  virtual void resync() override;
  virtual unsigned int getModifyCounter() const override;
  virtual bool isWritable() const override;
  virtual void deepCopy(const std::string& newName, const Record& dataManagerInfo,
                        const StorageOption&, int tableOption, bool valueCopy, int endianFormat,
                        bool noRows) const override;
  virtual TableDesc actualTableDesc() const override;
  virtual Record dataManagerInfo() const override;
  virtual TableRecord& keywordSet() override;
  virtual TableRecord& rwKeywordSet() override;
  virtual BaseColumn* getColumn(unsigned int columnIndex) const override;
  virtual BaseColumn* getColumn(const std::string& columnName) const override;
  virtual bool canAddRow() const override;
  virtual void addRow(rownr_t nrrow, bool initialize) override;
  virtual bool canRemoveRow() const override;
  virtual void removeRow(rownr_t rownr) override;
  virtual DataManager* findDataManager(const std::string& name, bool byColumn) const override;
  virtual void addColumn(const ColumnDesc& columnDesc, bool addToParent) override;
  virtual void addColumn(const ColumnDesc& columnDesc, const std::string& dataManager, bool byName,
                         bool addToParent) override;
  virtual void addColumn(const ColumnDesc& columnDesc, const DataManager& dataManager,
                         bool addToParent) override;
  virtual void addColumn(const TableDesc& tableDesc, const DataManager& dataManager,
                         bool addToParent) override;
  virtual bool canRemoveColumn(const Vector<std::string>& columnNames) const override;
  virtual void removeColumn(const Vector<std::string>& columnNames) override;
  virtual bool canRenameColumn(const std::string& columnName) const override;
  virtual void renameColumn(const std::string& newName, const std::string& oldName) override;
  virtual void renameHypercolumn(const std::string& newName, const std::string& oldName) override;
  virtual Vector<rownr_t> rowNumbers() const override;
  virtual BaseTable* root() override;
  virtual bool rowOrder() const override;
  virtual Vector<rownr_t>& rowStorage() override;
  virtual bool adjustRownrs(rownr_t nrrow, Vector<rownr_t>& rownrs,
                            bool determineOrder) const override;
  virtual std::shared_ptr<BaseTable> doSort(Block<BaseColumn*>&,
                                            const Block<std::shared_ptr<BaseCompare>>&,
                                            const Block<int>&, int,
                                            std::shared_ptr<Vector<rownr_t>>,
                                            std::shared_ptr<Vector<size_t>>) override;
  virtual void renameSubTables(const std::string& newName, const std::string& oldName) override;
  // </group>

 private:
  // Make an exception message with the name of the function.
  TableError makeError(const std::string& name) const;
};

}  // namespace casacore

#endif
