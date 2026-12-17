// # Aipsrc.cc: Class to read the aipsrc general resource files
// # Copyright (C) 1995,1996,1997,1998,2000,2001,2002,2003,2004,2016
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

#include <casacore/casa/System/Aipsrc.h>
#include <casacore/casa/Exceptions.h>
#include <casacore/casa/OS/EnvVar.h>
#include <casacore/casa/OS/RegularFile.h>
#include <casacore/casa/OS/Time.h>
#include <casacore/casa/Arrays/Vector.h>
#include <casacore/casa/Utilities/Assert.h>
#include <casacore/casa/BasicSL/String.h>
#include <casacore/casa/Utilities/Regex.h>
#include <casacore/casa/Utilities/MUString.h>
#include <casacore/casa/Quanta/MVTime.h>
#include <casacore/casa/iostream.h>
#include <casacore/casa/fstream.h>
#include <casacore/casa/sstream.h>

#include <string>

namespace casacore {  // # NAMESPACE CASACORE - BEGIN

// This is the function that does most of the work. It is pretty slow for
// large maps, but no real problem.

bool Aipsrc::matchKeyword(unsigned int &where, const std::string &keyword, unsigned int start) {
  for (unsigned int i = start; i < keywordPattern.nelements(); i++) {
    if (std::regex_search(keyword, std::regex(keywordPattern[i]))) {
      where = i;
      return true;
    }
  }
  return false;
}

bool Aipsrc::find(std::string &value, const std::string &keyword, unsigned int start) {
  std::call_once(theirCallOnceFlag, parse);
  return findNoParse(value, keyword, start);
}

bool Aipsrc::findNoParse(std::string &value, const std::string &keyword, unsigned int start) {
  unsigned int keyInMap;
  if (matchKeyword(keyInMap, keyword, start)) {
    value = keywordValue[keyInMap];
    return true;
  }
  return false;
}

bool Aipsrc::find(std::string &value, const std::string &keyword) {
  return find(value, keyword, 0);
}

bool Aipsrc::findNoHome(std::string &value, const std::string &keyword) {
  return find(value, keyword, fileEnd);
}

bool Aipsrc::find(std::string &value, const std::string &keyword,
                  const std::string &default_value) {
  return (find(value, keyword) ? true : (value = default_value, false));
}

bool Aipsrc::findNoHome(std::string &value, const std::string &keyword,
                        const std::string &default_value) {
  return (findNoHome(value, keyword) ? true : (value = default_value, false));
}

bool Aipsrc::find(unsigned int &value, const std::string &keyword, int Nname,
                  const std::string tname[]) {
  std::string res;
  if (find(res, keyword)) {
    value = MUString::minimaxNC(res, Nname, tname);
    return ((int)value < Nname ? true : false);
  }
  return false;
}

bool Aipsrc::find(unsigned int &value, const std::string &keyword,
                  const Vector<std::string> &tname) {
  std::string res;
  if (find(res, keyword)) {
    value = MUString::minimaxNC(res, tname);
    return (value < tname.nelements() ? true : false);
  }
  return false;
}

bool Aipsrc::find(unsigned int &value, const std::string &keyword, int Nname,
                  const std::string tname[], const std::string &default_value) {
  if (!find(value, keyword, Nname, tname)) {
    value = MUString::minimaxNC(default_value, Nname, tname);
    return false;
  }
  return true;
}

bool Aipsrc::find(unsigned int &value, const std::string &keyword, const Vector<std::string> &tname,
                  const std::string &default_value) {
  if (!find(value, keyword, tname)) {
    value = MUString::minimaxNC(default_value, tname);
    return false;
  }
  return true;
}

bool Aipsrc::findDir(std::string &foundDir, const std::string &lastPart,
                     const Vector<std::string> &prepends, const Vector<std::string> &appends,
                     bool useStds) {
  // Setup a string that is either "/" + lastPart or blank.
  std::string myLastPart("");
  if (lastPart != "") {
    myLastPart += "/" + lastPart;
  }
  // Note that this function returns as soon as possible, i.e. it goes until it
  // matches or runs out of possibilities.
  for (unsigned int i = 0; i < prepends.nelements(); ++i) {
    foundDir = prepends[i] + myLastPart;
    File testPath(foundDir);
    if (testPath.isDirectory()) {
      return true;
    }
  }
  if (useStds) {
    // Test . using lastPart or ., not "".
    if (lastPart != "") {
      foundDir = lastPart;
    } else {
      foundDir = ".";
    }
    File testDot(foundDir);
    if (testDot.isDirectory()) {
      return true;
    }
    foundDir = aipsHome() + myLastPart;
    File testAipsHome(foundDir);
    if (testAipsHome.isDirectory()) {
      return true;
    }
    foundDir = aipsRoot() + myLastPart;
    File testAipsRoot(foundDir);
    if (testAipsRoot.isDirectory()) {
      return true;
    }
  }
  for (unsigned int i = 0; i < appends.nelements(); ++i) {
    foundDir = appends[i] + myLastPart;
    File testPath(foundDir);
    if (testPath.isDirectory()) {
      return true;
    }
  }
  return false;
}

void Aipsrc::reRead() {
  parse();  // i.e. bypass theirCallOnce(parse)
}

double Aipsrc::lastRead() { return lastParse; }

const Block<std::string> &Aipsrc::values() {
  std::call_once(theirCallOnceFlag, parse);
  return keywordValue;
}

const Block<std::string> &Aipsrc::patterns() {
  std::call_once(theirCallOnceFlag, parse);
  return keywordPattern;
}

void Aipsrc::fillAips() {
  uhome = EnvironmentVariable::get("HOME");
  if (uhome.empty()) {
    throw AipsError(
        std::string("The HOME environment variable has not been set"
                    "\n\t(see system administrator)"));
  }

  std::string aipsPath;
  if (extAipsPath.empty()) {
    aipsPath = EnvironmentVariable::get("CASAPATH");
    if (aipsPath.empty()) {
      aipsPath = EnvironmentVariable::get("AIPSPATH");
    }
  } else {
    aipsPath = extAipsPath;
  }
  // Set the path to home if not defined in any way.
  if (aipsPath.empty()) {
    setAipsPath(uhome);
    aipsPath = extAipsPath;
  }
  int n = std::count(aipsPath.begin(), aipsPath.end(), ' ') +
          std::count(aipsPath.begin(), aipsPath.end(), '	') + 4;
  std::string *newdir = new std::string[n];
  n = split(aipsPath, newdir, n, Regex("[ 	]"));
  // Cater for non-existing fields
  for (int i = n; i < 4; i++) {
    newdir[i] = "UnKnOwN";
  }
  root = newdir[0];
  arch = root + "/" + newdir[1];
  site = arch + "/" + newdir[2];
  host = site + "/" + newdir[3];
  delete[] newdir;
}

void Aipsrc::setAipsPath(const std::string &path) {
  if (extAipsPath.empty()) {
    extAipsPath = path + " ";
  }
}

const std::string &Aipsrc::aipsRoot() {
  std::call_once(theirCallOnceFlag, parse);
  return root;
}

const std::string &Aipsrc::aipsArch() {
  std::call_once(theirCallOnceFlag, parse);
  return arch;
}

const std::string &Aipsrc::aipsSite() {
  std::call_once(theirCallOnceFlag, parse);
  return site;
}

const std::string &Aipsrc::aipsHost() {
  std::call_once(theirCallOnceFlag, parse);
  return host;
}

const std::string &Aipsrc::aipsHome() {
  std::call_once(theirCallOnceFlag, parse);
  return home;
}

unsigned int Aipsrc::registerRC(const std::string &keyword, std::vector<std::string> &nlst) {
  for (unsigned int n = 0; n < nlst.size(); n++) {
    if (nlst[n] == keyword) return n + 1;
  }
  nlst.push_back(keyword);
  return nlst.size();
}

unsigned int Aipsrc::registerRC(const std::string &keyword, const std::string &default_value) {
  const unsigned int n = Aipsrc::registerRC(keyword, string_names_);
  if (n > string_values_.size()) string_values_.resize(n);
  find(string_values_[n - 1], keyword, default_value);
  return n;
}

unsigned int Aipsrc::registerRC(const std::string &keyword, int Nname, const std::string tname[],
                                const std::string &default_value) {
  const unsigned int n = Aipsrc::registerRC(keyword, coded_names_);
  if (n > coded_values_.size()) coded_values_.resize(n);
  find(coded_values_[n - 1], keyword, Nname, tname, default_value);
  return n;
}

unsigned int Aipsrc::registerRC(const std::string &keyword, const Vector<std::string> &tname,
                                const std::string &default_value) {
  const unsigned int n = Aipsrc::registerRC(keyword, coded_names_);
  if (n > coded_values_.size()) coded_values_.resize(n);
  find(coded_values_[n - 1], keyword, tname, default_value);
  return n;
}

const std::string &Aipsrc::get(unsigned int keyword) {
  AlwaysAssert(keyword > 0 && keyword <= string_values_.size(), AipsError);
  return string_values_[keyword - 1];
}

const unsigned int &Aipsrc::get(unsigned int &code, unsigned int keyword) {
  AlwaysAssert(keyword > 0 && keyword <= coded_values_.size(), AipsError);
  code = coded_values_[keyword - 1];
  return coded_values_[keyword - 1];
}

void Aipsrc::set(unsigned int keyword, const std::string &default_value) {
  AlwaysAssert(keyword > 0 && keyword <= string_values_.size(), AipsError);
  string_values_[keyword - 1] = default_value;
}

void Aipsrc::set(unsigned int keyword, int Nname, const std::string tname[],
                 const std::string &default_value) {
  AlwaysAssert(keyword > 0 && keyword <= coded_values_.size(), AipsError);
  find(coded_values_[keyword - 1], std::to_string(keyword), Nname, tname, default_value);
}

void Aipsrc::set(unsigned int keyword, const Vector<std::string> &tname,
                 const std::string &default_value) {
  AlwaysAssert(keyword > 0 && keyword <= coded_values_.size(), AipsError);
  find(coded_values_[keyword - 1], std::to_string(keyword), tname, default_value);
}

void Aipsrc::save(unsigned int keyword) {
  AlwaysAssert(keyword > 0 && keyword <= string_values_.size(), AipsError);
  Aipsrc::save(string_names_[keyword - 1], string_values_[keyword - 1]);
}

void Aipsrc::save(unsigned int keyword, const std::string tname[]) {
  AlwaysAssert(keyword > 0 && keyword <= coded_values_.size(), AipsError);
  Aipsrc::save(coded_names_[keyword - 1], tname[coded_values_[keyword - 1]]);
}

void Aipsrc::save(unsigned int keyword, const Vector<std::string> &tname) {
  AlwaysAssert(keyword > 0 && keyword <= coded_values_.size(), AipsError);
  Aipsrc::save(coded_names_[keyword - 1], tname(coded_values_[keyword - 1]));
}

// Note that the parameters should not be references!
void Aipsrc::save(const std::string keyword, const std::string val) {
  static unsigned int nv_r = Aipsrc::registerRC("user.aipsrc.edit.keep", "5");
  static std::string editTxt = "# Edited at ";
  std::call_once(theirCallOnceFlag, parse);
  std::string filn(uhome + "/.aipsrc");
  std::string filno(filn + ".old");
  RegularFile fil(filn);
  RegularFile filo(filno);
  if (fil.exists()) {
    fil.move(filno, true);
  } else if (filo.exists()) {
    filo.remove();
  }
  ofstream ostr(filn.c_str(), ios::out);
  ostr << editTxt << MVTime(Time()).string(MVTime::YMD | MVTime::LOCAL, 0) << endl;
  ostr << keyword << ":	" << val << endl;
  fil = RegularFile(filno);
  char *buf = new char[8192];  // Single lines must fit in this
  if (fil.exists()) {
    std::string buffer;
    int nv = atoi(Aipsrc::get(nv_r).c_str());  // number to keep
    bool editSeen = false;                     // if edit line seen
    std::string editBuf;                       // edit line buffer
    int editCnt = 0;                           // count for edits
    std::string kwt = keyword + ":";           // keyword test
    ifstream istr(filno.c_str(), ios::in);
    while (istr.getline(buf, 8192)) {
      buffer = buf;
      if (editSeen) {
        if (buffer.starts_with(kwt)) {
          editCnt++;
          if (editCnt < nv) {  // copy
            ostr << editBuf << endl;
            ostr << buffer << endl;
          }
          editSeen = false;
          continue;
        } else {
          ostr << editBuf << endl;
        }
      }
      editSeen = (buffer.starts_with(editTxt));
      if (editSeen) {
        editBuf = buffer;
      } else {
        ostr << buffer << endl;
      }
    }
  }
  delete[] buf;
}

void Aipsrc::parse() {
  // Refill basic data
  fillAips();

  // If defined, use setting of CASARCFILES. Make sure it ends with a colon.
  std::string filelist = EnvironmentVariable::get("CASARCFILES");
  if (!filelist.empty()) {
    filelist += ':';
  } else {
    // Otherwise use CASAPATH.
    // This parse based on order HOME, AIPSROOT, AIPSHOST, AIPSSITE, AIPSARCH
    filelist = uhome + "/.casarc:";
    filelist += uhome + "/.casa/rc:";
    filelist += uhome + "/.aipsrc:";
    filelist += (root + "/.aipsrc:");
    filelist += (host + "/aipsrc:");
    filelist += (site + "/aipsrc:");
    filelist += (arch + "/aipsrc:");
  }
  doParse(filelist);

  std::string x;
  // Use findNoParse() variant to avoid recursion back into parse().
  if (findNoParse(x, std::string("user.aipsdir"), 0)) {
    home = x;
  } else {
    home = uhome + "/aips++";
  }
}

void Aipsrc::doParse(std::string &fileList) {
  Time x;
  lastParse = x.modifiedJulianDay();  // Save time of parse
  int nkw =
      Aipsrc::genParse(Aipsrc::keywordPattern, Aipsrc::keywordValue, Aipsrc::fileEnd, fileList);
  const std::string gs00(".");  // make correct patterns
  const std::string gs01("\\.");
  const std::string gs10("*");
  const std::string gs11(".*");
  std::string keyword;
  for (int i = 0; i < nkw; i++) {
    keyword = keywordPattern[i];
    ReplaceAllInPlace(keyword, gs00, gs01);
    ReplaceAllInPlace(keyword, gs10, gs11);
    keywordPattern[i] = "^" + keyword + "$";
  }
}

unsigned int Aipsrc::genParse(Block<std::string> &keywordPattern, Block<std::string> &keywordValue,
                              unsigned int &fileEnd, const std::string &fileList) {
  keywordValue.resize(0, true);  // Clear the old values if any
  keywordPattern.resize(0, true);
  Block<std::string> keywordFile;
  fileEnd = 0;
  unsigned int nkw = 0;  // # of keywords found
  int nfile = 0;         // # of files found

  // This here be the parse function. It looks through all the directories
  // looking for files to parse.

  int dirCount(std::count(fileList.begin(), fileList.end(), ':') + 1);
  std::string *directories = new std::string[dirCount];
  dirCount = split(fileList, directories, dirCount, ":");
  keywordFile.resize(dirCount);
  char *buf = new char[8192];
  for (int i = 0; i < dirCount; i++) {
    keywordFile[nfile] = directories[i];
    if (i == 0) fileEnd = nkw;

    //   Ok now if we have a filename let's see if we can open it
    if (!keywordFile[nfile].empty()) {
      File fil(keywordFile[nfile]);
      if (fil.exists()) {
        ifstream fileAipsrc(keywordFile[nfile].c_str(), ios::in);
        std::string buffer;
        std::string keyword;
        std::string value;
        const std::regex comm("^[ 	]*#");  // Comment line
        while (fileAipsrc.getline(buf, 8192)) {
          buffer = buf;
          if (buffer.empty() || std::regex_search(buffer, comm))  // Ignore comments
            continue;
          std::string::size_type inx = buffer.find(':');
          if (inx != std::string::npos) {
            keyword = buffer.substr(0, inx);
            value = buffer.substr(inx + 1);
            TrimInPlace(keyword);
            TrimInPlace(value);
            if (keyword.length() < 1) continue;
            while (nkw >= keywordPattern.nelements()) {
              keywordPattern.resize(2 * keywordPattern.nelements() + 1);
              keywordValue.resize(keywordPattern.nelements());
            }
            keywordValue[nkw] = value;
            keywordPattern[nkw] = keyword;
            nkw++;
            if (i == 0) fileEnd = nkw;
          }
        }
      }
    }
    nfile++;
  }
  delete[] buf;
  delete[] directories;

  // Resize static lists
  keywordValue.resize(nkw, true);
  keywordPattern.resize(nkw, true);

  return keywordValue.nelements();
}

void Aipsrc::show() { show(cout); }

void Aipsrc::show(ostream &oStream) {
  std::call_once(theirCallOnceFlag, parse);
  std::string nam;
  const std::string gs00(".*");
  const std::string gs01("*");
  const std::string gs10("\\.");
  const std::string gs11(".");
  oStream << keywordValue.nelements() << " keyword/value pairs found:" << endl;
  for (unsigned int j = 0; j < keywordValue.nelements(); j++) {
    nam = keywordPattern[j];
    ReplaceAllInPlace(nam, gs00, gs01);
    ReplaceAllInPlace(nam, gs10, gs11);
    oStream << j << ":	" << nam << ":	" << keywordValue[j] << endl;
  }
}

// General usage routines
unsigned int Aipsrc::genRestore(Vector<std::string> &namlst, Vector<std::string> &vallst,
                                const std::string &fileList) {
  unsigned int ef;
  Block<std::string> nl;
  Block<std::string> vl;
  int nkw = Aipsrc::genParse(nl, vl, ef, fileList);
  std::vector<std::string> names_la;
  std::vector<std::string> values_la;
  unsigned int n;
  for (int i = nkw - 1; i >= 0; i--) {           // reverse order to do aipsrc like
    if (nl[i].find('*') == std::string::npos) {  // no wild cards
      n = Aipsrc::registerRC(nl[i], names_la);
      if (n > values_la.size()) values_la.resize(n);
      values_la[n - 1] = vl[i];
    }
  }
  namlst = Vector<std::string>(names_la.begin(), names_la.end());
  vallst = Vector<std::string>(values_la.begin(), values_la.end());
  return namlst.nelements();
}

void Aipsrc::genSave(Vector<std::string> &namlst, Vector<std::string> &vallst,
                     const std::string &fnam) {
  static std::string editTxt = "# Saved at ";
  std::string filno(fnam + ".old");
  RegularFile fil(fnam);
  RegularFile filo(filno);
  if (fil.exists()) {
    fil.move(filno, true);
  } else if (filo.exists()) {
    filo.remove();
  }
  ofstream ostr(fnam.c_str(), ios::out);
  ostr << editTxt << MVTime(Time()).string(MVTime::YMD | MVTime::LOCAL, 0) << endl;
  for (int i = namlst.nelements() - 1; i >= 0; i--) {
    ostr << namlst(i) << ":	" << vallst(i) << endl;
  }
}

void Aipsrc::genSet(Vector<std::string> &namlst, Vector<std::string> &vallst,
                    const std::string &nam, const std::string &val) {
  std::vector<std::string> nl(namlst.begin(), namlst.end());
  unsigned int n = Aipsrc::registerRC(nam, nl);
  if (n > vallst.nelements()) vallst.resize(n, true);
  vallst(n - 1) = val;
  //   if (n > namlst.nelements()) namlst.resize(n, true);
  namlst.resize(0);
  namlst = Vector<std::string>(nl.begin(), nl.end());
}

bool Aipsrc::genUnSet(Vector<std::string> &namlst, Vector<std::string> &vallst,
                      const std::string &nam) {
  unsigned int n;
  unsigned int N = namlst.nelements();
  for (n = 0; n < N; n++) {
    if (namlst(n) == nam) break;
  }
  n++;
  if (n > N) return false;
  for (unsigned int i = n; i < N; i++) {
    namlst(i - 1) = namlst(i);
    vallst(i - 1) = vallst(i);
  }
  namlst.resize(N - 1, true);
  vallst.resize(N - 1, true);
  return true;
}

bool Aipsrc::genGet(std::string &val, Vector<std::string> &namlst, Vector<std::string> &vallst,
                    const std::string &nam) {
  unsigned int n;
  for (n = 0; n < namlst.nelements(); n++) {
    if (namlst(n) == nam) break;
  }
  n++;
  if (n > vallst.nelements()) return false;
  val = vallst(n - 1);
  return true;
}

// Static Initializations -- Only really want to read the files once

std::once_flag Aipsrc::theirCallOnceFlag;
double Aipsrc::lastParse = 0;
Block<std::string> Aipsrc::keywordPattern(0);
Block<std::string> Aipsrc::keywordValue(0);
unsigned int Aipsrc::fileEnd = 0;
std::string Aipsrc::extAipsPath = std::string();
std::string Aipsrc::root = std::string();
std::string Aipsrc::arch = std::string();
std::string Aipsrc::site = std::string();
std::string Aipsrc::host = std::string();
std::string Aipsrc::home = std::string();
std::string Aipsrc::uhome = std::string();
bool Aipsrc::filled = false;
std::vector<std::string> Aipsrc::string_values_;
std::vector<std::string> Aipsrc::string_names_;
std::vector<unsigned int> Aipsrc::coded_values_;
std::vector<std::string> Aipsrc::coded_names_;

}  // namespace casacore
