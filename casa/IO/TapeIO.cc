// # TapeIO.cc: Class for IO on a tape device
// # Copyright (C) 1999,2000,2001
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

#include <casacore/casa/IO/TapeIO.h>
#include <casacore/casa/OS/Path.h>
#include <casacore/casa/BasicSL/String.h>
#include <casacore/casa/Utilities/Assert.h>
#include <casacore/casa/Exceptions/Error.h>
#include <unistd.h>                // needed for ::close
#include <fcntl.h>                 // needed for ::open
#include <errno.h>                 // needed for errno
#include <casacore/casa/string.h>  // needed for strerror
#include <string>

#ifndef CASA_NOTAPE
// No tape support on Cray XT3 and OS-X 10.6
#if defined(AIPS_CRAY_PGI)
#define CASA_NOTAPE 1
#endif
#if defined(__APPLE__)
// MAC_OS_X_VERSION_MAX_ALLOWED reflects the version of the SDK being used
#include <AvailabilityMacros.h>
#if defined(MAC_OS_X_VERSION_10_6)
#if MAC_OS_X_VERSION_MAX_ALLOWED >= MAC_OS_X_VERSION_10_6
#define CASA_NOTAPE 1
#endif
#endif
#endif
#endif
#ifndef CASA_NOTAPE
#include <sys/mtio.h>  // needed for ioctl
#if defined(AIPS_SOLARIS) || defined(AIPS_DARWIN)
#include <sys/ioctl.h>  // needed for ioctl
#include <sys/types.h>  // needed for ioctl
#endif
#endif

namespace casacore {  // # NAMESPACE CASACORE - BEGIN

TapeIO::TapeIO()
    : ByteIO(),
      itsDevice(-1),
      itsOwner(false),
      itsReadable(false),
      itsWritable(false),
      itsSeekable(false),
      itsDeviceName("") {}

TapeIO::TapeIO(int fd) : ByteIO(), itsDevice(-1) { attach(fd); }

TapeIO::TapeIO(const Path& device, bool writable) : ByteIO(), itsDevice(-1) {
  attach(device, writable);
}

TapeIO::~TapeIO() { detach(); }

void TapeIO::attach(int fd) {
  if (itsDevice >= 0) detach();
  DebugAssert(itsDevice == -1, AipsError);
  itsOwner = false;
  itsDevice = fd;
  fillRWFlags();
  fillSeekable();
  itsDeviceName = std::string("");
}

void TapeIO::attach(const Path& device, bool writable) {
  if (itsDevice >= 0) detach();
  DebugAssert(itsDevice == -1, AipsError);
  itsOwner = true;
  itsDevice = TapeIO::open(device, writable);
  fillRWFlags();
  fillSeekable();
  itsDeviceName = device.absoluteName();
}

void TapeIO::write(int64_t size, const void* buf) {
  // Throw an exception if not writable.
  if (!itsWritable) {
    throw(AipsError("TapeIO object is not writable"));
  }
  if (::write(itsDevice, buf, size) != static_cast<int>(size)) {
    throw(AipsError(std::string("TapeIO: write error: ") + strerror(errno)));
  }
}

int64_t TapeIO::read(int64_t size, void* buf, bool throwException) {
  if (!itsReadable) {
    throw(AipsError("TapeIO::read - tape is not readable"));
  }
  int64_t bytesRead = ::read(itsDevice, buf, size);
  if (bytesRead < 0) {
    throw(AipsError(std::string("TapeIO::read - "
                           " error returned by system call: ") +
                    strerror(errno)));
  }
  if (bytesRead > size) {  // Should never be executed
    throw(AipsError("TapeIO::read - read more bytes than requested"));
  }
  if (bytesRead != size && throwException) {
    throw(AipsError("TapeIO::read - incorrect number of bytes read"));
  }
#if defined(AIPS_SOLARIS)
  // I assume a read of zero means we have hit the end of file. Solaris
  // requires an explicit skip to the next file UNLESS the bsd compatible
  // devices are used. The bsd compatible devices have a 'b' in the device
  // name. This test may fail if symlinks to the tape device are used.
  if (bytesRead == 0 && size != 0 && !Path(itsDeviceName).baseName().contains('b')) {
    skip(1);
  }
#endif
  return bytesRead;
}

void TapeIO::rewind() {
#ifndef CASA_NOTAPE
  struct mtop tapeCommand;
  tapeCommand.mt_op = MTREW;
  tapeCommand.mt_count = 1;
  int error = ::ioctl(itsDevice, MTIOCTOP, &tapeCommand);
  if (error != 0) {
    throw(AipsError(std::string("TapeIO::rewind - error returned by ioctl: ") + strerror(errno)));
  }
#endif
}

#ifndef CASA_NOTAPE
void TapeIO::skip(unsigned int howMany) {
  if (howMany > 0) {
    struct mtop tapeCommand;
    tapeCommand.mt_op = MTFSF;
    tapeCommand.mt_count = howMany;
    int error = ::ioctl(itsDevice, MTIOCTOP, &tapeCommand);
    if (error != 0) {
      throw(AipsError(std::string("TapeIO::skip - error returned by ioctl: ") + strerror(errno)));
    }
  }
}
#else
void TapeIO::skip(unsigned int) {}
#endif

#ifndef CASA_NOTAPE
void TapeIO::mark(unsigned int howMany) {
  DebugAssert(isWritable(), AipsError);
  if (howMany > 0) {
    struct mtop tapeCommand;
    tapeCommand.mt_op = MTWEOF;
    tapeCommand.mt_count = howMany;
    int error = ::ioctl(itsDevice, MTIOCTOP, &tapeCommand);
    if (error != 0) {
      throw(AipsError(std::string("TapeIO::mark - error returned by ioctl: ") + strerror(errno)));
    }
  }
}
#else
void TapeIO::mark(unsigned int) {}
#endif

bool TapeIO::fixedBlocks() const { return (getBlockSize() != 0) ? true : false; }

unsigned int TapeIO::fixedBlockSize() const { return getBlockSize(); }

void TapeIO::setFixedBlockSize(unsigned int sizeInBytes) {
  DebugAssert(sizeInBytes > 0, AipsError);
  setBlockSize(sizeInBytes);
}

void TapeIO::setVariableBlockSize() {
#if defined(AIPS_LINUX)
  setBlockSize(0);
#endif
}

#if (defined(AIPS_SOLARIS) || defined(AIPS_LINUX)) && !defined(CASA_NOTAPE)
void TapeIO::setBlockSize(unsigned int sizeInBytes) {
  struct mtop tapeCommand;
#if defined(AIPS_LINUX)
  tapeCommand.mt_op = MTSETBLK;
#else
  tapeCommand.mt_op = MTSRSZ;
#endif
  tapeCommand.mt_count = sizeInBytes;
  int error = ::ioctl(itsDevice, MTIOCTOP, &tapeCommand);
  if (error != 0) {
    throw(AipsError(std::string("TapeIO::setVariableBlockSize - ") +
                    std::string("error returned by ioctl: ") + strerror(errno)));
  }
#else
void TapeIO::setBlockSize(unsigned int) {
#endif
}

unsigned int TapeIO::getBlockSize() const {
#if (defined(AIPS_SOLARIS) || defined(AIPS_LINUX)) && !defined(CASA_NOTAPE)
#if defined(AIPS_LINUX)
  struct mtget tapeInquiry;
  int error = ::ioctl(itsDevice, MTIOCGET, &tapeInquiry);
  if (error != 0) {
    throw(AipsError(std::string("TapeIO::setVariableBlockSize - ") +
                    std::string("error returned by ioctl: ") + strerror(errno)));
  }
  return tapeInquiry.mt_dsreg & MT_ST_BLKSIZE_MASK;
#else
  struct mtdrivetype tapeInfo;
  struct mtdrivetype_request tapeInquiry;
  tapeInquiry.size = sizeof(struct mtdrivetype);
  tapeInquiry.mtdtp = &tapeInfo;
  int error = ::ioctl(itsDevice, MTIOCGETDRIVETYPE, &tapeInquiry);
  if (error != 0) {
    throw(AipsError(std::string("TapeIO::setVariableBlockSize - ") +
                    std::string("error returned by ioctl: ") + strerror(errno)));
  }
  return tapeInfo.bsize;
#endif
#else
  return 0;
#endif
}

int64_t TapeIO::doSeek(int64_t offset, ByteIO::SeekOption dir) {
  switch (dir) {
    case ByteIO::Begin:
      return ::lseek(itsDevice, offset, SEEK_SET);
    case ByteIO::End:
      return ::lseek(itsDevice, offset, SEEK_END);
    default:
      break;
  }
  return ::lseek(itsDevice, offset, SEEK_CUR);
}

int64_t TapeIO::length() { return -1; }

bool TapeIO::isReadable() const { return itsReadable; }

bool TapeIO::isWritable() const { return itsWritable; }

bool TapeIO::isSeekable() const { return itsSeekable; }

std::string TapeIO::fileName() const { return itsDeviceName; }

int TapeIO::open(const Path& device, bool writable) {
  int fd;
  const std::string& deviceString = device.absoluteName();
  char* devicePtr = (char*)deviceString.c_str();
  if (writable) {
    fd = ::open(devicePtr, O_RDWR);
  } else {
    fd = ::open(devicePtr, O_RDONLY);
  }
  if (fd == -1) {
    throw(AipsError("TapeIO: device " + deviceString +
                    " could not be opened: " + std::string(strerror(errno))));
  }
  return fd;
}

void TapeIO::close(int fd) {
  DebugAssert(fd >= 0, AipsError);
  if (::close(fd) == -1) {
    throw(AipsError(std::string("TapeIO: file could not be closed: ") + strerror(errno)));
  }
}

void TapeIO::detach() {
  if (itsOwner) {
    if (isWritable()) mark(1);
    TapeIO::close(itsDevice);
    itsOwner = false;
    itsDeviceName = std::string("");
  }
  itsDevice = -1;
  itsSeekable = itsReadable = itsWritable = false;
}

void TapeIO::fillRWFlags() {
  if (itsDevice < 0) {
    itsReadable = false;
    itsWritable = false;
    return;
  }
  int flags = fcntl(itsDevice, F_GETFL);
  if ((flags & O_RDWR) == O_RDWR) {
    itsReadable = true;
    itsWritable = true;
  } else if ((flags & O_RDONLY) == O_RDONLY) {
    itsReadable = true;
    itsWritable = false;
  } else if ((flags & O_WRONLY) == O_WRONLY) {
    itsReadable = false;
    itsWritable = true;
  } else {
    itsReadable = false;
    itsWritable = false;
  }
}

void TapeIO::fillSeekable() {
  if (itsDevice < 0) {
    itsSeekable = false;
    return;
  }
  itsSeekable = (seek(0, ByteIO::Current) >= 0);
}

}  // namespace casacore
