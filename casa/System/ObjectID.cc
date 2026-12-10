// # <ClassFileName.h>: this defines <ClassName>, which ...
// # Copyright (C) 1996,1997,1998,1999,2000,2001,2003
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

#include <casacore/casa/System/ObjectID.h>
#include <casacore/casa/OS/HostInfo.h>
#include <casacore/casa/Utilities/Regex.h>
#include <casacore/casa/Utilities/Assert.h>

#include <casacore/casa/sstream.h>
#include <casacore/casa/iostream.h>

#include <string>

namespace casacore {  // # NAMESPACE CASACORE - BEGIN

ObjectID::ObjectID(bool makeNull)
    : sequence_number_p(0), process_id_p(0), creation_time_p(0), hostname_p("") {
  if (!makeNull) {
    sequence_number_p = sequence_number();
    process_id_p = HostInfo::processID();
    creation_time_p = int(HostInfo::secondsFrom1970() + 0.499);
    hostname_p = HostInfo::hostName();
  }
}

ObjectID::ObjectID(int sequence, int pid, int time, const std::string &hostname)
    : sequence_number_p(sequence), process_id_p(pid), creation_time_p(time), hostname_p(hostname) {
  // Nothing
}

ObjectID::ObjectID(const ObjectID &other)
    : sequence_number_p(other.sequence_number_p),
      process_id_p(other.process_id_p),
      creation_time_p(other.creation_time_p),
      hostname_p(other.hostname_p) {
  // Nothing
}

ObjectID &ObjectID::operator=(const ObjectID &other) {
  if (this != &other) {
    sequence_number_p = other.sequence_number_p;
    process_id_p = other.process_id_p;
    creation_time_p = other.creation_time_p;
    hostname_p = other.hostname_p;
  }
  return *this;
}

bool ObjectID::isNull() const {
  return (sequence_number_p == 0 && process_id_p == 0 && creation_time_p == 0 && hostname_p == "");
}

bool ObjectID::operator==(const ObjectID &other) const {
  return (sequence_number_p == other.sequence_number_p && process_id_p == other.process_id_p &&
          creation_time_p == other.creation_time_p && hostname_p == other.hostname_p);
}

bool ObjectID::operator!=(const ObjectID &other) const { return (!(*this == other)); }

int ObjectID::sequence_number() {
  static int seqno = -1;
  seqno++;
  return seqno;
}

void ObjectID::toString(std::string &out) const {
  out = "";
  if (isNull()) {
    return;
  }

  ostringstream os;
  os << "sequence=" << sequence() << " host=" << hostName() << " pid=" << pid()
     << " time=" << creationTime();
  out = os.str();
}

static bool toInt(int &val, std::string &error, const std::string &in) {
  error = "";
  val = 0;
  int len = in.length();
  if (len == 0) {
    error = "No digits in number.";
    return false;
  }
  for (int i = 0; i < len; i++) {
    char digit = in[i];
    int diff = digit - '0';
    if (diff < 0 || diff > 9) {
      error = std::string("Illegal character (") + digit + ") in number";
      return false;
    }
    val = 10 * val + diff;
  }
  return true;
}

bool ObjectID::fromString(std::string &error, const std::string &in) {
  error = "";
  *this = ObjectID(true);
  if (in == "") {
    return true;  // Null string is the null object!
  }

  // Allow for extra fields.
  std::string parsed[8];  // keyword=value for each String
  int found = split(in, parsed, sizeof(parsed) / sizeof(std::string), Regex("[ \t,]+"));
  if (found <= 0) {
    error = std::string("Could not parse string: ") + in;
    return false;
  }

  bool foundSeq = false, foundHost = false, foundPid = false, foundTime = false;
  std::string host;
  int seq, pid, time;
  bool ok = true;

  std::string splitup[2];

  std::string &key = splitup[0];
  std::string &val = splitup[1];
  for (int i = 0; ok && i < found; i++) {
    key = "";
    val = "";
    split(parsed[i], splitup, 2, "=");
    ReplaceAllInPlace(val, " ", "");
    if (key == "sequence") {
      if (foundSeq || !toInt(seq, error, val)) {
        ok = false;
        error = std::string("Error parsing 'sequence': ") + error;
      } else {
        foundSeq = true;
      }
    } else if (key == "host") {
      if (!foundHost && val != "") {
        host = val;
        foundHost = true;
      } else {
        ok = false;
        error = std::string("Illegal host field in: ") + in;
      }
    } else if (key == "pid") {
      if (foundPid || !toInt(pid, error, val)) {
        ok = false;
        error = std::string("Error parsing 'pid': ") + error;
      } else {
        foundPid = true;
      }
    } else if (key == "time") {
      if (foundTime || !toInt(time, error, val)) {
        ok = false;
        error = std::string("Error parsing 'time': ") + error;
      } else {
        foundTime = true;
      }
    }
  }

  if (ok) {
    if (foundSeq && foundPid && foundHost && foundTime) {
      *this = ObjectID(seq, pid, time, host);
    } else {
      ok = false;
      error = "Could not find all of sequence, host, pid, and time";
    }
  }
  return ok;
}

ostream &operator<<(ostream &os, const ObjectID &id) {
  std::string tmp;
  id.toString(tmp);
  os << "[" << tmp << "]";
  return os;
}

}  // namespace casacore
