// # StreamIO.h: Class for connection oriented IO to/from a socket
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

#ifndef CASA_STREAMIO_H
#define CASA_STREAMIO_H

#include <casacore/casa/aips.h>
#include <casacore/casa/IO/ByteIO.h>

#include <string>

namespace casacore {  // # NAMESPACE CASACORE - BEGIN

// <summary>Class for IO on connection oriented socket</summary>

// <use visibility=export>

// <reviewed reviewer="" date="yyyy/mm/dd" tests="" demos="">
// </reviewed>

// <prerequisite>
//    <li> <linkto class=ByteIO>ByteIO</linkto> class
//    <li> Tape descriptors
// </prerequisite>

// <synopsis>
// This class is a specialization of class
// <linkto class=ByteIO>ByteIO</linkto>. It uses a file descriptor
// to read/write data to a Internet (AF_INET) stream.
// <p>
// </synopsis>

// <example>
// </example>

// <motivation>
// This class was needed for the online version of the VLA filler.
// </motivation>

class StreamIO : public ByteIO {
 public:
  // Construct a stream that is attached to the specified host on the specified
  // portnumber. Name lookup is not currently done so that the dotted quad
  // notation must be used.
  StreamIO(const std::string& hostname, unsigned short portNumber);

  // The destructor closes the file.
  virtual ~StreamIO();

  // Write the specified number of bytes.
  virtual void write(int64_t size, const void* buf);

  // Read <src>size</src> bytes from the tape. Returns the number of bytes
  // actually read or a negative number if an error occured. Will throw an
  // exception (AipsError) if the requested number of bytes could not be read,
  // or an error occured, unless throwException is set to false.
  virtual int64_t read(int64_t size, void* buf, bool throwException = true);

  // Get the length of the stream.  Not a meaningful function for this
  // class and this function always returns -1.
  virtual int64_t length();

  // Is the stream readable? This function always returns true.
  virtual bool isReadable() const;

  // Is the stream writable? This function always returns true.
  virtual bool isWritable() const;

  // Is the stream seekable? This function always returns false.
  virtual bool isSeekable() const;

 protected:
  // Reset the position pointer to the given value. It returns the new
  // position. As stream devices are not seekable calling this function will
  // always throw an AipsError exception.
  virtual int64_t doSeek(int64_t offset, ByteIO::SeekOption);

 private:
  // The following functions are made private so that the compiler does not
  // generate default ones. They cannot be used and are not defined.
  StreamIO(const StreamIO& other);
  StreamIO& operator=(const StreamIO& other);

  int itsSockDesc;
};

}  // namespace casacore

#endif
