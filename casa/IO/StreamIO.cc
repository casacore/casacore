// # StreamIO.cc: Class for IO to a connection oriented socket
// # Copyright (C) 2001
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

#include <casacore/casa/IO/StreamIO.h>
#include <casacore/casa/BasicSL/String.h>
#include <casacore/casa/Utilities/Regex.h>
#include <casacore/casa/Utilities/Copy.h>
#include <casacore/casa/Exceptions/Error.h>

// # No socket support on Cray XT3 Catamount (yet)
#ifndef AIPS_CRAY_PGI
#include <netinet/in.h>
#include <arpa/inet.h>   // Definition of sockaddr_in
#include <sys/socket.h>  // Definition of sockaddr & socket function
#include <netdb.h>
#endif
#include <unistd.h>  // needed for ::close
#include <cstring>   //# for memcpy with gcc-4.3
#include <string>

namespace casacore {  // # NAMESPACE CASACORE - BEGIN

StreamIO::StreamIO(const std::string& hostname, unsigned short portNumber) : ByteIO(), itsSockDesc(-1) {
#ifdef AIPS_CRAY_PGI
  throw AipsError("StreamIO is not supported on Cray XT3");
#else
  // Do hostname lookup!
  struct sockaddr_in serverInfo;
  memset(&serverInfo, 0, sizeof(serverInfo));
  serverInfo.sin_family = AF_INET;

  const std::regex anyLetters("[A-Za-z]");
  if (std::regex_search(hostname, anyLetters)) {
    struct hostent* hp = gethostbyname(hostname.c_str());
    memcpy((char*)&serverInfo.sin_addr, (char*)hp->h_addr, hp->h_length);
    serverInfo.sin_family = hp->h_addrtype;
  } else {
    serverInfo.sin_addr.s_addr = inet_addr(hostname.c_str());
  }
  serverInfo.sin_port = htons(portNumber);

  itsSockDesc = socket(AF_INET, SOCK_STREAM, 0);
  if (itsSockDesc < 0) {
    throw(AipsError("StreamIO::StreamIO - cannot attach a socket to host " + std::string(hostname) +
                    " on port " + std::to_string(portNumber)));
  }
  if (connect(itsSockDesc, reinterpret_cast<sockaddr*>(&serverInfo), sizeof(serverInfo)) < 0) {
    throw(AipsError("StreamIO::StreamIO - cannot connect to host " + std::string(hostname) +
                    " on port " + std::to_string(portNumber)));
  }
#endif
}

StreamIO::~StreamIO() {
  if (itsSockDesc > 0) {
    ::close(itsSockDesc);
  }
}

void StreamIO::write(int64_t size, const void* buf) {
  int64_t bytesToWrite = size;
  const char* bytePtr = static_cast<const char*>(buf);
  while (bytesToWrite > 0) {
    const int64_t bytesWritten = ::write(itsSockDesc, bytePtr, bytesToWrite);
    if (bytesWritten <= 0) {
      const std::string fString = "StreamIO::write - cannot write ";
      if (bytesToWrite == size) {
        throw(AipsError(fString + std::string("any data to the socket")));
      } else {
        throw(AipsError(fString + std::string("all the data to the socket")));
      }
    }
    bytePtr += bytesWritten;
    bytesToWrite -= bytesWritten;
  }
}

int64_t StreamIO::read(int64_t size, void* buf, bool throwException) {
  int64_t bytesToRead = size;
  char* bytePtr = static_cast<char*>(buf);
  while (bytesToRead > 0) {
    const int64_t bytesRead = ::read(itsSockDesc, bytePtr, bytesToRead);
    if (bytesRead < 0) {
      throw(AipsError(std::string("StreamIO::read - ") + std::string("Error returned by system call")));
    }
    if (bytesRead > bytesToRead) {
      throw(AipsError("StreamIO::read - read more bytes than requested"));
    }
    if (bytesRead == 0) {
      break;
    }
    bytesToRead -= bytesRead;
    bytePtr += bytesRead;
  }
  if (bytesToRead != 0 && throwException) {
    throw(AipsError("StreamIO::read - incorrect number of bytes read"));
  }
  return size - bytesToRead;
}

int64_t StreamIO::doSeek(int64_t, ByteIO::SeekOption) {
  throw(AipsError("StreamIO::doSeek - streams are not seekable."));
  return -1;
}

int64_t StreamIO::length() { return -1; }

bool StreamIO::isReadable() const { return true; }

bool StreamIO::isWritable() const { return true; }

bool StreamIO::isSeekable() const { return false; }

}  // namespace casacore
