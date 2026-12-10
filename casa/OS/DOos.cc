// # DOos.cc: Functions used to implement the DO functionality
// # Copyright (C) 1999,2000,2001,2002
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
#include <casacore/casa/OS/DOos.h>
#include <casacore/casa/OS/Path.h>
#include <casacore/casa/OS/File.h>
#include <casacore/casa/OS/RegularFile.h>
#include <casacore/casa/OS/Directory.h>
#include <casacore/casa/OS/DirectoryIterator.h>
#include <casacore/casa/OS/SymLink.h>
#include <casacore/casa/IO/LockFile.h>
#include <algorithm>
#include <casacore/casa/Exceptions/Error.h>

#include <string>

namespace casacore {  // # NAMESPACE CASACORE - BEGIN

Vector<bool> DOos::isValidPathName(const Vector<std::string>& pathName) {
  Vector<bool> result(pathName.nelements());
  for (unsigned int i = 0; i < pathName.nelements(); i++) {
    if (pathName(i).empty()) {
      result(i) = false;
    } else {
      File file(pathName(i));
      result(i) = (file.exists() || file.canCreate());
    }
  }
  return result;
}

Vector<bool> DOos::fileExists(const Vector<std::string>& pathName, bool follow) {
  Vector<bool> result(pathName.nelements());
  for (unsigned int i = 0; i < pathName.nelements(); i++) {
    if (pathName(i).empty()) {
      result(i) = false;
    } else {
      File file(pathName(i));
      if (follow && file.isSymLink()) {
        file = File(SymLink(file).followSymLink());
      }
      result(i) = file.exists();
    }
  }
  return result;
}

Vector<std::string> DOos::fileType(const Vector<std::string>& pathName, bool follow) {
  Vector<std::string> result(pathName.nelements());
  for (unsigned int i = 0; i < pathName.nelements(); i++) {
    File file(pathName(i));
    if (file.isRegular(follow)) {
      result(i) = "Regular File";
    } else if (file.isDirectory(follow)) {
      File tab(pathName(i) + "/table.dat");
      if (tab.isRegular(follow)) {
        result(i) = "Table";
      } else {
        result(i) = "Directory";
      }
    } else if (file.isSymLink()) {
      result(i) = "SymLink";
    } else if (!file.exists()) {
      result(i) = "Invalid";
    } else {
      result(i) = "Unknown";
    }
  }
  return result;
}

Vector<std::string> DOos::fileNames(const std::string& directoryName,
                                    const std::string& fileNamePattern,
                                    const std::string& fileTypes, bool all, bool follow) {
  // Determine if and how to select on file type.
  bool takeRegular = (fileTypes.find('r') != std::string::npos);
  bool takeDirectory = (fileTypes.find('d') != std::string::npos);
  bool takeSymLink = (fileTypes.find('s') != std::string::npos);
  bool takeReadable = (fileTypes.find('R') != std::string::npos);
  bool takeWritable = (fileTypes.find('W') != std::string::npos);
  bool takeExecutable = (fileTypes.find('X') != std::string::npos);
  bool checkType = (takeRegular || takeDirectory || takeSymLink);
  bool checkAcc = (takeReadable || takeWritable || takeExecutable);
  bool check = (checkType || checkAcc);
  // Set up the iterator. Default pattern is all.
  Vector<std::string> result;
  Directory dir(directoryName);
  unsigned int n = 0;
  DirectoryIterator iter(dir);
  if (!fileNamePattern.empty()) {
    iter = DirectoryIterator(dir, Regex(Regex::fromPattern(fileNamePattern)));
  }
  // Iterate through the directory and add matching name to result.
  // Skip names starting with . if all is false.
  for (; !iter.pastEnd(); iter++) {
    std::string name = iter.name();
    if (name[0] != '.' || all) {
      if (check) {
        File file(directoryName + '/' + name);
        if (checkType) {
          if (!((takeRegular && file.isRegular(follow)) ||
                (takeDirectory && file.isDirectory(follow)) || (takeSymLink && file.isSymLink()))) {
            continue;
          }
        }
        if (checkAcc) {
          if (!((takeReadable && file.isReadable()) || (takeWritable && file.isWritable()) ||
                (takeExecutable && file.isExecutable()))) {
            continue;
          }
        }
      }
      if (n >= result.nelements()) {
        result.resize(result.nelements() + 100, true);
      }
      result(n++) = name;
    }
  }
  result.resize(n, true);
  return result;
}

void DOos::makeDirectory(const Vector<std::string>& directoryName, bool makeParent) {
  for (unsigned int i = 0; i < directoryName.nelements(); i++) {
    File file(directoryName(i));
    if (file.exists()) {
      throw(AipsError("DOos::makeDirectory - a file " + directoryName(i) + " already exists"));
    }
    // First make parent directory if allowed and if needed.
    if (makeParent) {
      std::string parent = Path(directoryName(i)).dirName();
      if (!File(parent).exists()) {
        Vector<std::string> parName(1);
        parName(0) = parent;
        makeDirectory(parName, makeParent);
      }
    }
    Directory dir(file);
    dir.create(false);
  }
}

Vector<std::string> DOos::fullName(const Vector<std::string>& fileName) {
  Vector<std::string> result(fileName.nelements());
  for (unsigned int i = 0; i < fileName.nelements(); i++) {
    result(i) = Path(fileName(i)).absoluteName();
  }
  return result;
}

Vector<std::string> DOos::dirName(const Vector<std::string>& fileName) {
  Vector<std::string> result(fileName.nelements());
  for (unsigned int i = 0; i < fileName.nelements(); i++) {
    result(i) = Path(Path(fileName(i)).absoluteName()).dirName();
  }
  return result;
}

Vector<std::string> DOos::baseName(const Vector<std::string>& fileName) {
  Vector<std::string> result(fileName.nelements());
  for (unsigned int i = 0; i < fileName.nelements(); i++) {
    result(i) = Path(Path(fileName(i)).absoluteName()).baseName();
  }
  return result;
}

Vector<double> DOos::fileTime(const Vector<std::string>& fileName, int whichTime, bool follow) {
  Vector<double> result(fileName.nelements());
  for (unsigned int i = 0; i < fileName.nelements(); i++) {
    File file(fileName(i));
    if (!file.exists()) {
      throw(AipsError("DOos::fileTime - file " + fileName(i) + " does not exist"));
    }
    if (follow && file.isSymLink()) {
      file = File(SymLink(file).followSymLink());
    }
    // Note that MJD 40587 is 1-1-1970 which is the starting time of
    // the file times.
    double time;
    if (whichTime == 2) {
      time = file.modifyTime();
    } else if (whichTime == 3) {
      time = file.statusChangeTime();
    } else {
      time = file.accessTime();
    }
    result(i) = 40587 + time / (24 * 3600);
  }
  return result;
}

Vector<double> DOos::totalSize(const Vector<std::string>& fileName, bool follow) {
  Vector<double> result(fileName.nelements());
  for (unsigned int i = 0; i < fileName.nelements(); i++) {
    File file(fileName(i));
    if (!file.exists()) {
      throw(AipsError("DOos::totalSize - file " + fileName(i) + " does not exist"));
    }
    double size = 0;
    if (!file.isDirectory(follow)) {
      if (file.isRegular(follow)) {
        size = RegularFile(file).size();
      }
    } else {
      DirectoryIterator iter(file);
      // Iterate through the directory.
      for (; !iter.pastEnd(); iter++) {
        size += totalSize(fileName(i) + '/' + iter.name(), follow);
      }
    }
    result(i) = size;
  }
  return result;
}

double DOos::totalSize(const std::string& fileName, bool follow) {
  File file(fileName);
  double size = 0;
  if (file.exists()) {
    if (!file.isDirectory(follow)) {
      if (file.isRegular(follow)) {
        size = RegularFile(file).size();
      }
    } else {
      DirectoryIterator iter(file);
      // Iterate through the directory.
      for (; !iter.pastEnd(); iter++) {
        size += totalSize(fileName + '/' + iter.name(), follow);
      }
    }
  }
  return size;
}

Vector<double> DOos::freeSpace(const Vector<std::string>& fileName, bool follow) {
  Vector<double> result(fileName.nelements());
  for (unsigned int i = 0; i < fileName.nelements(); i++) {
    File file(fileName(i));
    if (file.isDirectory(follow)) {
      result(i) = Directory(file).freeSpace();
    } else if (file.isRegular(follow) || file.isSymLink()) {
      std::string name = Path(Path(fileName(i)).absoluteName()).dirName();
      result(i) = Directory(name).freeSpace();
    } else {
      throw(AipsError("DOos::freeSpace - file " + fileName(i) + " does not exist"));
    }
  }
  return result;
}

void DOos::copy(const std::string& to, const std::string& from, bool overwrite, bool follow) {
  File file(from);
  if (!file.exists()) {
    throw(AipsError("DOos::copy - file " + from + " does not exist"));
  }
  if (file.isRegular(follow)) {
    RegularFile(file).copy(to, overwrite);
  } else if (file.isDirectory(follow)) {
    Directory(file).copy(to, overwrite);
  } else if (file.isSymLink()) {
    SymLink(file).copy(to, overwrite);
  } else {
    throw(AipsError("DOos::copy - file " + from +
                    " is not a regular file "
                    "directory, nor symlink"));
  }
}

void DOos::move(const std::string& to, const std::string& from, bool overwrite, bool follow) {
  File file(from);
  if (!file.exists()) {
    throw(AipsError("DOos::move - file " + from + " does not exist"));
  }
  if (file.isRegular(follow)) {
    RegularFile(file).move(to, overwrite);
  } else if (file.isDirectory(follow)) {
    Directory(file).move(to, overwrite);
  } else if (file.isSymLink()) {
    SymLink(file).copy(to, overwrite);
  } else {
    throw(AipsError("DOos::move - file " + from +
                    " is not a regular file "
                    "directory, nor symlink"));
  }
}

void DOos::remove(const std::string& fileName, bool recursive, bool mustExist, bool follow) {
  remove(Vector<std::string>(1, fileName), recursive, mustExist, follow);
}

void DOos::remove(const Vector<std::string>& fileNames, bool recursive, bool mustExist,
                  bool follow) {
  unsigned int i;
  if (mustExist) {
    for (i = 0; i < fileNames.nelements(); i++) {
      File file(fileNames(i));
      if (!file.exists()) {
        throw(AipsError("DOos::remove - file " + fileNames(i) + " does not exist"));
      }
    }
  }
  for (i = 0; i < fileNames.nelements(); i++) {
    File file(fileNames(i));
    if (file.exists()) {
      if (file.isRegular(follow)) {
        RegularFile rfile(file);
        rfile.remove();
      } else if (file.isDirectory(follow)) {
        Directory dir(file);
        if (recursive) {
          dir.removeRecursive();
        } else {
          dir.remove();
        }
      } else if (file.isSymLink()) {
        SymLink symlink(file);
        symlink.remove();
      } else {
        throw(AipsError("DOos::remove - file " + fileNames(i) +
                        " is not a regular file, directory, nor symlink"));
      }
    }
  }
}

Vector<int> DOos::lockInfo(const std::string& tableName) {
  Vector<int> result(3);
  unsigned int pid;
  bool permLocked;
  result(0) = LockFile::showLock(pid, permLocked, tableName + "/table.lock");
  result(1) = pid;
  result(2) = (permLocked ? 1 : 0);
  return result;
}

}  // namespace casacore
