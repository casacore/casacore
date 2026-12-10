// # UnitMap.cc: defines the UnitMap class containing standard unit definitions
// # Copyright (C) 1994-2002,2007,2016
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

#include <casacore/casa/Quanta/UnitMap.h>
#include <casacore/casa/Utilities/MUString.h>
#include <casacore/casa/Utilities/Regex.h>
#include <casacore/casa/iostream.h>

#include <string>

namespace casacore {  // # NAMESPACE CASACORE - BEGIN

// Initialize statics.
std::mutex UnitMap::fitsMutex;

UnitMap::UnitMap() {}

UnitMap::~UnitMap() {}

bool UnitMap::getCache(const std::string& s, UnitVal& val) {
  map<std::string, UnitVal>& mapCache = getMapCache();
  map<std::string, UnitVal>::iterator pos = mapCache.find(s);
  if (pos == mapCache.end()) {
    val = UnitVal();
    return false;
  }
  val = pos->second;
  return true;
}

bool UnitMap::getPref(const std::string& s, UnitName& name, UMaps* maps) {
  // maps can be passed in to avoid recursive getUnit calls during static initialization.
  UMaps& mapsref = (maps ? *maps : getMaps());
  map<std::string, UnitName>& mapPref = mapsref.mapPref;
  map<std::string, UnitName>::iterator pos = mapPref.find(s);
  if (pos == mapPref.end()) {
    name = UnitName();
    return false;
  }
  name = pos->second;
  return true;
}

bool UnitMap::getUnit(const std::string& s, UnitName& name, UMaps* maps) {
  // maps can be passed in to avoid recursive getUnit calls during static initialization.
  UMaps& mapsref = (maps ? *maps : getMaps());
  map<std::string, UnitName>& mapUser = mapsref.mapUser;
  map<std::string, UnitName>& mapCust = mapsref.mapCust;
  map<std::string, UnitName>& mapSI = mapsref.mapSI;
  map<std::string, UnitName>::iterator pos;
  if ((pos = mapUser.find(s)) != mapUser.end() || (pos = mapCust.find(s)) != mapCust.end() ||
      (pos = mapSI.find(s)) != mapSI.end()) {
  } else {
    name = UnitName();
    return false;
  }
  name = pos->second;
  return true;
}

void UnitMap::putCache(const std::string& s, const UnitVal& val) {
  map<std::string, UnitVal>& mapCache = getMapCache();
  if (!s.empty()) {
    mapCache.insert(map<std::string, UnitVal>::value_type(s, val));
  }
}

void UnitMap::putUser(const std::string& s, const UnitVal& val) {
  const std::string empty("");
  UnitMap::putUser(s, val, empty);
}

void UnitMap::putUser(const std::string& s, const UnitVal& val, const std::string& name) {
  UnitName loc(s, val, name);
  UnitMap::putUser(loc);
}

void UnitMap::putUser(const UnitName& name) {
  map<std::string, UnitName>& mapUser = getMaps().mapUser;
  map<std::string, UnitName>& mapCust = getMaps().mapCust;
  map<std::string, UnitName>& mapSI = getMaps().mapSI;
  map<std::string, UnitName>::iterator pos;
  if ((pos = mapUser.find(name.getName())) != mapUser.end() ||
      (pos = mapCust.find(name.getName())) != mapCust.end() ||
      (pos = mapSI.find(name.getName())) != mapSI.end())
    clearCache();
  mapUser.insert(map<std::string, UnitName>::value_type(name.getName(), name));
}

void UnitMap::removeUser(const std::string& s) {
  map<std::string, UnitName>& mapUser = getMaps().mapUser;
  map<std::string, UnitName>::iterator pos = mapUser.find(s);
  if (pos != mapUser.end()) {
    mapUser.erase(pos);
    clearCache();
  }
}

void UnitMap::removeUser(const UnitName& name) { UnitMap::removeUser(name.getName()); }

const std::string& UnitMap::getStringFITS(unsigned int which) {
  static const std::string FITSstring[N_FITS] = {"beam", "d",  "deg", "deg", "Hz", "Jy",    "K",
                                            "K",    "km", "m",   "m",   "Pa", "pixel", "s",
                                            "s",    "s",  "V",   "a",   "a"};
  return FITSstring[which];
}

bool UnitMap::getNameFITS(const UnitName*& name, unsigned int which) {
  static const UnitName FITSunit[N_FITS] = {
      UnitName("BEAM", UnitVal(1.0, getStringFITS(0)), "dimensionless beam"),
      UnitName("DAYS", UnitVal(1.0, getStringFITS(1)), "day"),
      UnitName("DEGREES", UnitVal(1.0, getStringFITS(2)), "degree"),
      UnitName("DEG", UnitVal(1.0, getStringFITS(3)), "degree"),
      UnitName("HZ", UnitVal(1.0, getStringFITS(4)), "hertz"),
      UnitName("JY", UnitVal(1.0, getStringFITS(5)), "jansky"),
      UnitName("KELVINS", UnitVal(1.0, getStringFITS(6)), "kelvin"),
      UnitName("KELVIN", UnitVal(1.0, getStringFITS(7)), "kelvin"),
      UnitName("KM", UnitVal(1.0, getStringFITS(8)), "km"),
      UnitName("METERS", UnitVal(1.0, getStringFITS(9)), "meter"),
      UnitName("M", UnitVal(1.0, getStringFITS(10)), "meter"),
      UnitName("PASCAL", UnitVal(1.0, getStringFITS(11)), "pascal"),
      UnitName("PIXEL", UnitVal(1.0, getStringFITS(12)), "dimensionless pixel"),
      UnitName("SECONDS", UnitVal(1.0, getStringFITS(13)), "second"),
      UnitName("SEC", UnitVal(1.0, getStringFITS(14)), "second"),
      UnitName("S", UnitVal(1.0, getStringFITS(15)), "second"),
      UnitName("VOLTS", UnitVal(1.0, getStringFITS(16)), "volt"),
      UnitName("YEARS", UnitVal(1.0, getStringFITS(17)), "year"),
      UnitName("YEAR", UnitVal(1.0, getStringFITS(18)), "year")};
  if (which >= N_FITS) {
    return false;
  }
  name = &FITSunit[which];
  return true;
}

void UnitMap::addFITS() {
  UMaps& maps = getMaps();
  // Could be optimized using C++11 std::call_once(), but infrequently called.
  // If to be optimized, do note clearFITS() below (but not used atm).
  // Double checked locking is unsafe pre-C++11!
  std::lock_guard<std::mutex> lock(UnitMap::fitsMutex);
  if (!maps.doneFITS) {
    unsigned int cnt = 0;
    const UnitName* Fname;
    while (UnitMap::getNameFITS(Fname, cnt)) {
      UnitMap::putUser(*Fname);
      cnt++;
    }
    maps.doneFITS = true;
  }
}

void UnitMap::clearFITS() {
  UMaps& maps = getMaps();
  std::lock_guard<std::mutex> lock(UnitMap::fitsMutex);
  if (maps.doneFITS) {
    unsigned int cnt = 0;
    const UnitName* Fname;
    while (UnitMap::getNameFITS(Fname, cnt)) {
      UnitMap::removeUser(*Fname);
      cnt++;
    }
    maps.doneFITS = false;
  }
}

Unit UnitMap::fromFITS(const Unit& un) {
  static const Regex sepa("[^a-zA-Z]");
  MUString mus(un.getName());
  std::string y;
  std::string z;
  const UnitName* nam;
  while (!mus.eos()) {
    if (mus.testChar(sepa))
      y += std::string(1, mus.getChar());
    else {
      z = mus.getAlpha();
      for (unsigned int i = 0; i < N_FITS; i++) {
        getNameFITS(nam, i);
        if (z == nam->getName()) {
          z = getStringFITS(i);
          break;
        }
      }
      y += z;
    }
  }
  return Unit(y);
}

Unit UnitMap::toFITS(const Unit& un) {
  static const Regex sepa("[^a-zA-Z]");
  MUString mus(un.getName());
  std::string y;
  std::string z;
  const UnitName* nam;
  while (!mus.eos()) {
    if (mus.testChar(sepa))
      y += std::string(1, mus.getChar());
    else {
      z = mus.getAlpha();
      for (int i = N_FITS - 1; i >= 0; i--) {
        if (z == getStringFITS(i)) {
          getNameFITS(nam, i);
          z = nam->getName();
          break;
        }
      }
      y += z;
    }
  }
  return Unit(y);
}

void UnitMap::clearCache() { getMapCache().clear(); }

void UnitMap::listPref() { listPref(cout); }

void UnitMap::listPref(ostream& os) {
  map<std::string, UnitName>& mapPref = getMaps().mapPref;
  for (map<std::string, UnitName>::iterator i = mapPref.begin(); i != mapPref.end(); ++i) {
    os << "    " << i->second << endl;
  }
}

void UnitMap::listDef() { listDef(cout); }

void UnitMap::listDef(ostream& os) {
  map<std::string, UnitName>& mapDef = getMaps().mapDef;
  for (map<std::string, UnitName>::iterator i = mapDef.begin(); i != mapDef.end(); ++i) {
    os << "    " << i->second << endl;
  }
}

void UnitMap::listSI() { listSI(cout); }

void UnitMap::listSI(ostream& os) {
  map<std::string, UnitName>& mapSI = getMaps().mapSI;
  for (map<std::string, UnitName>::iterator i = mapSI.begin(); i != mapSI.end(); ++i) {
    os << "    " << i->second << endl;
  }
}

void UnitMap::listCust() { listCust(cout); }

void UnitMap::listCust(ostream& os) {
  map<std::string, UnitName>& mapCust = getMaps().mapCust;
  for (map<std::string, UnitName>::iterator i = mapCust.begin(); i != mapCust.end(); ++i) {
    os << "    " << i->second << endl;
  }
}

void UnitMap::listUser() { listUser(cout); }

void UnitMap::listUser(ostream& os) {
  map<std::string, UnitName>& mapUser = getMaps().mapUser;
  for (map<std::string, UnitName>::iterator i = mapUser.begin(); i != mapUser.end(); ++i) {
    os << "    " << i->second << endl;
  }
}

void UnitMap::list() { list(cout); }

void UnitMap::list(ostream& os) {
  UMaps& maps = getMaps();
  os << "Prefix table (" << maps.mapPref.size() << "):" << endl;
  listPref(os);
  os << "Defining unit table (" << maps.mapDef.size() << "):" << endl;
  listDef(os);
  os << "SI unit table (" << maps.mapSI.size() << "):" << endl;
  listSI(os);
  os << "Customary unit table (" << maps.mapCust.size() << "):" << endl;
  listCust(os);
  os << "User unit table (" << maps.mapUser.size() << "):" << endl;
  listUser(os);
}

void UnitMap::listCache() { listCache(cout); }

void UnitMap::listCache(ostream& os) {
  map<std::string, UnitVal>& mapCache = getMapCache();
  os << "Cached unit table (" << mapCache.size() << "):" << endl;
  for (map<std::string, UnitVal>::iterator i = mapCache.begin(); i != mapCache.end(); ++i) {
    os << "    " << UnitName(i->first, i->second) << endl;
  }
}

const map<std::string, UnitName>& UnitMap::givePref() { return getMaps().mapPref; }

const map<std::string, UnitName>& UnitMap::giveDef() { return getMaps().mapDef; }
const map<std::string, UnitName>& UnitMap::giveSI() { return getMaps().mapSI; }

const map<std::string, UnitName>& UnitMap::giveCust() { return getMaps().mapCust; }

const map<std::string, UnitName>& UnitMap::giveUser() { return getMaps().mapUser; }

const map<std::string, UnitVal>& UnitMap::giveCache() { return getMapCache(); }

UMaps& UnitMap::getMaps() {
  // Note that C++11 guarantees that the static is initialized only once,
  // even in a multi-threaded program.
  // But no recursivity should occur.
  static UMaps maps;
  return maps;
}

map<std::string, UnitVal>& UnitMap::getMapCache() {
  // Note that C++11 guarantees that the static is initialized only once,
  // even in a multi-threaded program.
  static map<std::string, UnitVal> mapCache;
  return mapCache;
}

void UMaps::init() {
  // Initialize the maps
  // Known prefixes
  UnitMap::initUMPrefix(*this);
  // Defining SI units
  UnitMap::initUMSI1(*this);
  UnitMap::initUMSI2(*this);
  // non-SI customary units
  UnitMap::initUMCust1(*this);
  UnitMap::initUMCust2(*this);
  UnitMap::initUMCust3(*this);
  // FITS not done yet.
  doneFITS = false;
}

}  // namespace casacore
