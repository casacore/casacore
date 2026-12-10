// # Path.cc: Class to define a pathname
// # Copyright (C) 1993,1994,1995,1996,1997,1998,1999,2000,2001,2002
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

#include <casacore/casa/OS/Path.h>
#include <casacore/casa/OS/EnvVar.h>
#include <casacore/casa/Arrays/Vector.h>
#include <casacore/casa/Arrays/ArrayUtil.h>
#include <casacore/casa/IO/ArrayIO.h>
#include <casacore/casa/Utilities/Assert.h>
#include <casacore/casa/Exceptions.h>

#include <pwd.h>                   // needed for getpwnam
#include <unistd.h>                // needed for pathconf
#include <limits.h>                // needed for PATH_MAX, etc.
#include <ctype.h>                 // needed for isprint
#include <stdlib.h>                // needed for realpath
#include <errno.h>                 // needed for errno
#include <string>
#include <casacore/casa/string.h>  // needed for strerror

namespace casacore {  // # NAMESPACE CASACORE - BEGIN

// The maximum number of bytes in a pathname is 255 (_POSIX_PATH_MAX)
// Definition for POSIX systems
#if defined(_POSIX_PATH_MAX)
const unsigned int pathmax_posix = _POSIX_PATH_MAX;
#else
const unsigned int pathmax_posix = 255;
#endif

// The maximum number of bytes in a pathname is PATH_MAX
#if defined(PATH_MAX)
static unsigned int pathMax = PATH_MAX;
#else
static unsigned int pathMax = 0;
#endif

const unsigned int PATH_MAX_GUESS = 1024;  // if PATH_MAX is indeterminate
                                           // we're not guaranteed this is adequate.

// The maximum number of bytes in a filename is 14 (_POSIX_NAME_MAX)
// Definition for POSIX systems
#if defined(_POSIX_NAME_MAX)
const unsigned int namemax_posix = _POSIX_NAME_MAX;
#else
const unsigned int namemax_posix = 14;
#endif

// The maximum number of bytes in a filename is NAME_MAX
#if defined(NAME_MAX)
static unsigned int nameMax = NAME_MAX;
#else
static unsigned int nameMax = 0;
#endif

const unsigned int NAME_MAX_GUESS = 255;  // if NAME_MAX is indeterminate
                                          // we're not guaranteed this is adequate. '

Path::Path() : itsOriginalPathName(".") {}

Path::Path(const std::string& pathName) : itsOriginalPathName(pathName) {
  if (itsOriginalPathName.empty()) {
    itsOriginalPathName = ".";
  }
}

Path::Path(const Path& that) : itsOriginalPathName(that.itsOriginalPathName) {}

Path::~Path() {}

Path& Path::operator=(const Path& that) {
  if (this != &that) {
    itsOriginalPathName = that.itsOriginalPathName;
    itsAbsolutePathName = that.itsAbsolutePathName;
    itsExpandedPathName = that.itsExpandedPathName;
  }
  return *this;
}

void Path::append(const std::string& string) {
  if (!string.empty()) {
    if (itsOriginalPathName.back() != '/' && string.front() != '/') {
      itsOriginalPathName += "/";
    }
    itsOriginalPathName += string;
    itsAbsolutePathName = "";
    itsExpandedPathName = "";
  }
}

const std::string& Path::expandedName() const {
  if (itsExpandedPathName.empty()) {
    itsExpandedPathName = expandName(itsOriginalPathName);
  }
  return itsExpandedPathName;
}

const std::string& Path::absoluteName() const {
  if (itsAbsolutePathName.empty()) {
    itsAbsolutePathName = removeDots(makeAbsoluteName(expandedName()));
  }
  return itsAbsolutePathName;
}

std::string Path::resolvedName() const {
  char name[PATH_MAX + 1];
  char* ptr = realpath(absoluteName().c_str(), name);
  if (ptr == nullptr) {
    throw AipsError("resolvedName(" + absoluteName() + ") failed: " + strerror(errno));
  }
  return std::string(name);
}

bool Path::isValid() const {
  // Check if the length of the pathname is not too long
  if (itsOriginalPathName.length() > getMaxPathNameSize()) {
    return false;
  }
  // Check if pathname contains double slashes
  if (itsOriginalPathName.find("//") != std::string::npos) {
    return false;
  }
  // Check if pathname contains non-printables
  unsigned int i;
  for (i = 0; i < itsOriginalPathName.length(); i++) {
    if (isprint(itsOriginalPathName[i]) == 0) {
      return false;
    }
  }

  // Check if the length of the pathname is not too long
  if (itsOriginalPathName.length() > getMaxPathNameSize()) {
    return false;
  }

  // Check if filenames are not too long
  std::string subPathname[30];
  std::string sep = "/";
  unsigned int nw = split(itsOriginalPathName, subPathname, 15, sep);
  unsigned int nameSize = getMaxNameSize();
  for (i = 0; i < nw; i++) {
    if (subPathname[i].length() > nameSize) {
      return false;
    }
  }
  return true;
}

bool Path::isStrictlyPosix() const {
  // Check if the length of the pathname is not too long, according POSIX
  // standard
  if (itsOriginalPathName.length() > pathmax_posix) {
    return false;
  }
  // Check if pathname contains double slashes
  if (itsOriginalPathName.find("//") != std::string::npos) {
    return false;
  }
  // Check if pathname contains non-printables
  unsigned int i;
  for (i = 0; i < itsOriginalPathName.length(); i++) {
    if (!isprint(itsOriginalPathName[i])) {
      return false;
    }
  }

  // Check if filenames are not too long, according POSIX standard
  std::string subPathname[30];
  std::string sep = "/";
  unsigned int nw = split(itsOriginalPathName, subPathname, 15, sep);
  for (i = 0; i < nw; ++i) {
    if (subPathname[i].length() > namemax_posix) return false;
  }
  return true;
}

unsigned int Path::length() const { return itsOriginalPathName.length(); }

unsigned int Path::maxLength() const { return getMaxPathNameSize(); }

std::string Path::baseName() const {
  // Determine from expanded path name.
  std::string name = expandedName();
  // Search last slash.
  // Get rid of trailing slash.
  int len = name.length();
  if (len > 0 && name[len - 1] == '/') {
    len--;
  }
  int i = len;
  while (--i >= 0 && name[i] != '/') {
  }
  // The base name is the part from the slash till the end.
  return name.substr(i + 1, len - i - 1);
}

std::string Path::dirName() const {
  std::string name = expandedName();
  // Search last slash.
  // Get rid of trailing slash (except if name consists of a slash only).
  int i = name.length();
  if (i > 1 && name[i - 1] == '/') {
    i--;
  }
  while (--i >= 0 && name[i] != '/') {
  }
  // If no slash, the dirname is the current directory.
  if (i < 0) {
    return ".";
  }
  // If the slash found is not the first character, skip it.
  if (i > 0) {
    i--;
  }
  return name.substr(0, i + 1);
}

unsigned int Path::getMaxPathNameSize() {
  // pathMax is not defined(<0) then pathconf sets pathMax,
  // if this doesn't work pathMax will get the value of PATH_MAX_GUESS
  if (pathMax == 0) {
#if defined(AIPS_CRAY_PGI)
    pathMax = PATH_MAX_GUESS;
#else
    pathMax = pathconf("/", _PC_PATH_MAX) < 0 ? pathMax : PATH_MAX_GUESS;
#endif
  }
  return pathMax;
}

unsigned int Path::getMaxNameSize() {
  // nameMax is not defined (<0) then pathconf sets nameMax,
  // if this doesn't work nameMax will get the value of PATH_MAX_GUESS
  if (nameMax == 0) {
#if defined(AIPS_CRAY_PGI)
    nameMax = NAME_MAX_GUESS;
#else
    nameMax = pathconf("/", _PC_NAME_MAX) < 0 ? nameMax : NAME_MAX_GUESS;
#endif
  }
  return nameMax;
}

std::string Path::expandName(const std::string& inString) const {
  std::string tempString(inString);
  unsigned int cursor = 0;
  unsigned int i = 0;
  bool flag = true;
  unsigned int count = 0;
  // Flag is set true if an environment variable is detected. When this
  // happens more then 25 times, there is probably a recursive variable set.
  // In that case an exception will be thrown.
  while (flag && count < 25) {
    // flag is false, if there is not an environment variable
    // the name will not be checked again
    flag = false;
    count++;     // count is increased when the string is
    cursor = 0;  // walked through
    // Replace tilde with the name of the home directory
    if (tempString.front() == '~') {
      if (tempString.length() == 1 || tempString[1] == '/') {
        // To get the home directory, environment variable HOME is used.
        std::string name(EnvironmentVariable::get("HOME"));
        if (!name.empty()) {
          tempString.erase(0, 1);
          tempString.insert(0, name);
        }
      } else {
        tempString.erase(0, 1);
        getNextName(tempString, cursor);
        std::string temp(tempString.substr(0, cursor));
        // The password file is used to get the home directory
        // of "~name"
        // This cannot be done on the CRAY XT3 CATAMOUNT as it
        // does not support sockets.
#ifdef AIPS_CRAY_PGI
        tempString.prepend("~");
#else
        passwd* passWd = getpwnam(temp.c_str());
        if (passWd != nullptr) {
          tempString.erase(0, cursor);
          tempString.insert(0, passWd->pw_dir);
          cursor = 0;
        } else {
          tempString.insert(0, "~");
        }
#endif
      }
    }
    i = 0;
    if (tempString.size() > 0 && tempString[0] == '/') {
      i = 1;
    }
    while (i < tempString.length()) {
      cursor = i;
      getNextName(tempString, i);  // i is set on the next name
      // See if an env.var is given
      std::string::size_type dpos = tempString.find('$', cursor);
      if (dpos != std::string::npos) {
        std::string::size_type last = i;
        std::string dName(tempString.substr(int(dpos + 1), int((i - dpos) - 1)));
        if (dName[0] == '{') {
          std::string::size_type bracePos = dName.find('}');
          if (bracePos != std::string::npos) {
            last = dpos + 1 + bracePos + 1;
            dName = dName.substr(1, bracePos - 1);
          } else {
            dpos = std::string::npos;
          }
        }
        if (dpos != std::string::npos) {
          std::string name(EnvironmentVariable::get(dName));
          if (!name.empty()) {
            std::string res(name);
            res.insert(0, tempString.substr(0, dpos));
            res += tempString.substr(last);
            // Update the index for the changed part.
            i = last + int(res.size()) - int(tempString.size());
            tempString = res;
            // flag is set true, so the name will be checked again
            // for environment variables
            flag = true;
          }
        }
      }
      i++;  // go past slash
    }
  }
  if (flag) {
    // An exception is thrown if the string is checked more then 25 times
    throw(AipsError("Path::expandName: recursive environment variable"));
  }
  return tempString;
}

std::string Path::makeAbsoluteName(const std::string& inString) const {
  // If the first char is a slash the name is already absolute.
  if (inString.front() == '/') {
    return inString;
  }
  // Otherwise we have a relative pathname.
  std::string workString(inString);
  if (workString == ".") {
    workString = "";
  } else if (workString.starts_with("./")) {
    workString = workString.substr(2);
  }
  // Get the working directory and prepend it.
  // getcwd returns a null pointer if it fails.
  char temp[1024];
  AlwaysAssert(getcwd(temp, 1024), AipsError);
  std::string tempString(temp);
  // Return the working directory when no input string left.
  if (workString.empty()) {
    return tempString;
  }
  // Append a / if needed.
  if (tempString.back() != '/') {
    tempString += '/';
  }
  tempString += workString;
  return tempString;
}

std::string Path::removeDots(const std::string& inString) const {
  // Split the name at the slashes.
  Vector<std::string> parts(strToVector(inString, '/'));
  Vector<unsigned int> validParts(parts.nelements());
  std::string dot(".");
  std::string dotdot("..");
  unsigned int nvalid = 0;
  unsigned int i;
  // Count the number of valid parts and keep their index.
  // Ignore blanks and . parts.
  // A .. part removes an entry from the valid list (if possible).
  for (i = 0; i < parts.nelements(); i++) {
    if (!(parts(i).empty() || parts(i) == dot)) {
      if (parts(i) == dotdot) {
        if (nvalid > 0) {
          nvalid--;
        }
      } else {
        validParts(nvalid++) = i;
      }
    }
  }
  // Combine the parts into the output string.
  // Start it with a slash if the input started with a slash.
  std::string outString;
  bool doSlash = (parts(0).empty());
  for (i = 0; i < nvalid; i++) {
    if (doSlash) {
      outString += '/';
    }
    outString += parts(validParts(i));
    doSlash = true;
  }
  return outString;
}

void Path::getNextName(const std::string& inString, unsigned int& count) const {
  // Sets count on the next slash or on the end of the string
  size_t inx = inString.find('/', count);
  if (inx == std::string::npos) {
    count = inString.length();
  } else {
    count = inx;
  }
}

std::string Path::stripDirectory(const std::string& name, const std::string& otherName) {
  // Add trailing slash if not there.
  std::string dir(Path(otherName).absoluteName());
  if (dir.back() != '/') {
    dir += '/';
  }
  int leng = dir.length();
  // Convert name to an absolute path name.
  std::string aName(Path(name).absoluteName());
  // If directory is contained in this name, return name without it.
  // Prepend by ././ indicating full name is removed.
  if (leng > 0) {
    int aleng = aName.length();
    if (aleng > leng && aName.substr(0, leng) == dir) {
      return "././" + aName.substr(leng);
    } else {
      // No match; see if name matches start of otherName.
      // If so, append /. to remainder of otherName.
      if (aleng + 1 < leng && dir.substr(0, aleng + 1) == aName + '/') {
        return dir.substr(aleng + 1) + '.';
      }
      // No match; now compare using the directory part only.
      dir = Path(dir).dirName() + '/';
      while (dir.length() >= 2 && dir[0] == '.' && dir[1] == '/') {
        dir = dir.substr(2);
      }
      leng = dir.length();
      if (leng > 0) {
        if (aName.length() > static_cast<unsigned int>(leng) && aName.substr(0, leng) == dir) {
          // The leading ./ indicates that directory is removed.
          return "./" + aName.substr(leng);
        }
      }
    }
  }
  if (leng == 0) {
    // Also relative if the parent is this directory and the
    // subtable is relative.
    if (name[0] != '/' && name[0] != '$' && name[0] != '~') {
      return "./" + name;
    }
  }
  // Nothing could be stripped.
  // Return original name after removing possible leading ./
  std::string tName(name);
  while (tName.length() >= 2 && tName[0] == '.' && tName[1] == '/') {
    tName = tName.substr(2);
  }
  return tName;
}

std::string Path::addDirectory(const std::string& name, const std::string& otherName) {
  // If a directory was stripped off, add the directory of the parent.
  // Otherwise use the name as such.
  // Note that dirName will use the expanded name.
  // Start with removing possible leading ./
  std::string tName(name);
  while (tName.length() >= 2 && tName[0] == '.' && tName[1] == '/') {
    tName = tName.substr(2);
  }
  // If anything was removed, we have to add the directory.
  if (tName.length() < name.length()) {
    // If ./ was removed, add directory of otherName.
    // Otherwise add the full otherName.
    Path dir(otherName);
    if (tName.length() == name.length() - 2) {
      dir = Path(dir.dirName());
    }
    dir.append(tName);
    return dir.originalName();
  } else {
    // If name ends in /. and if it matches the end of otherName,
    // we have to return the remainder of otherName.
    int leng = tName.length();
    if (leng >= 3 && tName[leng - 2] == '/' && tName[leng - 1] == '.') {
      leng -= 2;
      std::string oName(otherName);
      int oleng = oName.length();
      if (oleng >= leng + 2 && '/' + tName.substr(0, leng) == oName.substr(oleng - leng - 1)) {
        return oName.substr(0, oleng - leng - 1);
      }
    }
  }
  return tName;
}

}  // namespace casacore
