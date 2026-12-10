// # TableLogSink.h: Save log messages in a Casacore Table
// # Copyright (C) 1996,1997,1998,2000,2001,2003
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

#ifndef TABLES_TABLELOGSINK_H
#define TABLES_TABLELOGSINK_H

// # Includes
#include <casacore/casa/aips.h>
#include <casacore/casa/Logging/LogSink.h>
#include <casacore/casa/Logging/LogFilter.h>
#include <casacore/tables/Tables/Table.h>
#include <casacore/tables/Tables/ScalarColumn.h>
#include <casacore/tables/Tables/ArrayColumn.h>
#include <casacore/casa/Utilities/Assert.h>
#include <casacore/casa/Exceptions/Error.h>

#include <string>

namespace casacore {  // # NAMESPACE CASACORE - BEGIN

// # Forward Declarations
class TableDesc;
class SetupNewTable;

// <summary>
// Save log messages in a Casacore Table
// </summary>

// <use visibility=export>

// <reviewed reviewer="wbrouw" date="1996/08/21" tests="tLogging.cc" demos="dLogging.cc">
// </reviewed>

// <prerequisite>
//   <li> <linkto class=LogSinkInterface>LogSinkInterface</linkto>
//   <li> <linkto module=Tables>Tables</linkto>
// </prerequisite>
//
// <etymology>
// Log to a Casacore Table.
// </etymology>
//
// <synopsis>
// Unlike the other classes derived from
// <linkto class=LogSinkInterface>LogSinkInterface</linkto>, there are utility
// functions in this class which might be of some modest interest. In
// particular, the member functions which define the structure of the table
// and define the column names might be of interest.
//
// This class posts messages which pass the filter to a Casacore
// <linkto class=Table>Table</linkto>. It puts every field of the
// <linkto class=LogMessage>LogMessage</linkto> into its own column.
// </synopsis>
//
// <example>
// See <linkto file="Logging.h">Logging.h</linkto>.
// </example>
//
// <motivation>
// "Persistent" log messages must be stored in a Table.
// </motivation>
//
// <todo asof="2001/06/12">
//   <li> Allow a subset of the columns to be written? e.g., only time,
//        message, and priority.
//   <li> Allow time sorting in concatenate?
// </todo>

class TableLogSink : public LogSinkInterface {
 public:
  // If <src>fileName</src> exists, attach and append to it, otherwise create
  // a table with that name. If the table exists, it must have all the
  // required columns defined by <src>logTableDescription()</src>.
  // <group>
  TableLogSink(LogMessage::Priority filter, const std::string& fileName);
  TableLogSink(const LogFilterInterface& filter, const std::string& fileName);
  // </group>

  // Open the log table for readonly.
  // If needed, reopenRW can be used later to define a filter and
  // to open the logtable for writing.
  explicit TableLogSink(const std::string& fileName);

  // After copying, both sinks will write to the same <src>Table</src>.
  // <group>
  TableLogSink(const TableLogSink& other);
  TableLogSink& operator=(const TableLogSink& other);
  // </group>

  ~TableLogSink();

  // Reopen the logtable for read/write (if needed).
  // When it actually reopens, the given filter will be used.
  void reopenRW(const LogFilterInterface& filter);

  // If the message passes the filter, write it to the log table.
  virtual bool postLocally(const LogMessage& message);

  // Get number of messages in sink.
  virtual unsigned int nelements() const;

  // Get given part of the i-th message from the sink.
  // <group>
  virtual double getTime(unsigned int i) const;
  virtual std::string getPriority(unsigned int i) const;
  virtual std::string getMessage(unsigned int i) const;
  virtual std::string getLocation(unsigned int i) const;
  virtual std::string getObjectID(unsigned int i) const;
  // </group>

  // Access to the actual log table and its columns.
  // <note role=caution>
  // Functions <src>time, priority, message, location, objectID</src>
  // return a null <src>ScalarColumn</src> object when the logtable is
  // not writable. Using it may result in using a null pointer
  // causing a core dump. In debug mode it is checked if the object
  // is not null.
  // </note>
  // <group>
  const Table& table() const;
  Table& table();
  const ScalarColumn<double>& roTime() const;
  ScalarColumn<double>& time();
  const ScalarColumn<std::string>& roPriority() const;
  ScalarColumn<std::string>& priority();
  const ScalarColumn<std::string>& roMessage() const;
  ScalarColumn<std::string>& message();
  const ScalarColumn<std::string>& roLocation() const;
  ScalarColumn<std::string>& location();
  const ScalarColumn<std::string>& roObjectID() const;
  ScalarColumn<std::string>& objectID();
  // </group>

  // Defines the minimal set of columns in the table (more may exist, but
  // are ignored.
  enum Columns {
    // MJD in seconds, UT. (Double.)
    TIME,
    // Message importance. (String).
    PRIORITY,
    // Informational message. (String).
    MESSAGE,
    // Source code origin of the log message. Usually a combination of
    // class name, method name, file name and line number, but any String
    // is legal.
    LOCATION,
    // ObjectID of distributed object that created the message (String).
    // If empty, no OBJECT_ID was set.
    OBJECT_ID
  };

  // Turn the <src>Columns</src> enum into a String which is the actual
  // column name in the <src>Table</src>.
  static std::string columnName(Columns which);

  // Description of the log table. You can use this if, e.g., you do not
  // want to use the storage managers that this class creates by default
  // (currently Miriad).
  static TableDesc logTableDescription();

  // Write out any pending output to the table.
  virtual void flush(bool global = true);

  // Write a message (usually from another logsink) into the local one.
  virtual void writeLocally(double time, const std::string& message, const std::string& priority,
                            const std::string& location, const std::string& objectID);

  // Clear the local sink (i.e. remove all messages from it).
  virtual void clearLocally();

  // Returns the id for this class.
  static std::string localId();
  // Returns the id of the LogSink in use.
  std::string id() const;

  // Make a LogSink for a TableLogSink with a new table.
  // Default filter is <src>NORMAL</src>.
  // <group>
  static LogSink makeSink(const std::string& fileName);
  static LogSink makeSink(LogMessage::Priority filter, const std::string& fileName);
  static LogSink makeSink(const LogFilterInterface& filter, const std::string& fileName);
  // </group>

 private:
  // Avoid duplicating code in copy ctor and assignment operator
  void copy_other(const TableLogSink& other);
  // Make a new log table.
  void makeTable(SetupNewTable&);
  // Attach the column objects and create unit keywor if needed.
  void attachCols();
  // Initialize the object.
  void init(const std::string& fileName);

  Table log_table_p;
  ScalarColumn<double> time_p;
  ScalarColumn<std::string> priority_p;
  ScalarColumn<std::string> message_p;
  // Origin
  ScalarColumn<std::string> location_p;
  // ObjectID
  ScalarColumn<std::string> id_p;
};

// # Inlines
inline const Table& TableLogSink::table() const { return log_table_p; }
inline Table& TableLogSink::table() { return log_table_p; }

inline const ScalarColumn<double>& TableLogSink::roTime() const { return time_p; }
inline ScalarColumn<double>& TableLogSink::time() { return time_p; }
inline const ScalarColumn<std::string>& TableLogSink::roPriority() const { return priority_p; }
inline ScalarColumn<std::string>& TableLogSink::priority() { return priority_p; }
inline const ScalarColumn<std::string>& TableLogSink::roLocation() const { return location_p; }
inline ScalarColumn<std::string>& TableLogSink::location() { return location_p; }
inline const ScalarColumn<std::string>& TableLogSink::roObjectID() const { return id_p; }
inline ScalarColumn<std::string>& TableLogSink::objectID() { return id_p; }
inline const ScalarColumn<std::string>& TableLogSink::roMessage() const { return message_p; }
inline ScalarColumn<std::string>& TableLogSink::message() { return message_p; }

inline LogSink TableLogSink::makeSink(const std::string& fileName) {
  return makeSink(LogFilter(), fileName);
}
inline LogSink TableLogSink::makeSink(LogMessage::Priority filter, const std::string& fileName) {
  return makeSink(LogFilter(filter), fileName);
}

}  // namespace casacore

#endif
