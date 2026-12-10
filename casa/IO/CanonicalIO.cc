// # CanonicalIO.cc: Class for IO in canonical format
// # Copyright (C) 1996,1999,2001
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

#include <casacore/casa/IO/CanonicalIO.h>
#include <casacore/casa/OS/CanonicalConversion.h>
#include <casacore/casa/IO/ByteIO.h>

#include <string>

namespace casacore {  // # NAMESPACE CASACORE - BEGIN

CanonicalIO::CanonicalIO(const std::shared_ptr<ByteIO>& byteIO, unsigned int bufferLength)
    : TypeIO(byteIO), itsBuffer(new char[bufferLength]), itsBufferLength(bufferLength) {}

CanonicalIO::CanonicalIO(const CanonicalIO& that)
    : TypeIO(that),
      itsBuffer(new char[that.itsBufferLength]),
      itsBufferLength(that.itsBufferLength) {}

CanonicalIO& CanonicalIO::operator=(const CanonicalIO& that) {
  if (this != &that) {
    TypeIO::operator=(that);
    if (itsBufferLength != that.itsBufferLength) {
      delete[] itsBuffer;
      itsBufferLength = that.itsBufferLength;
      itsBuffer = new char[itsBufferLength];
    }
  }
  return *this;
}

CanonicalIO::~CanonicalIO() { delete[] itsBuffer; }

size_t CanonicalIO::write(size_t nvalues, const bool* value) {
  return TypeIO::write(nvalues, value);
}

size_t CanonicalIO::write(size_t nvalues, const char* value) {
  if (CONVERT_CAN_CHAR) {
    if (nvalues * SIZE_CAN_CHAR <= itsBufferLength) {
      CanonicalConversion::fromLocal(itsBuffer, value, nvalues);
      itsByteIO->write(nvalues * SIZE_CAN_CHAR, itsBuffer);
    } else {
      char* tempBuffer = new char[nvalues * SIZE_CAN_CHAR];
      CanonicalConversion::fromLocal(tempBuffer, value, nvalues);
      itsByteIO->write(nvalues * SIZE_CAN_CHAR, tempBuffer);
      delete[] tempBuffer;
    }
  } else {
    itsByteIO->write(nvalues * sizeof(char), value);
  }
  return nvalues * SIZE_CAN_CHAR;
}

size_t CanonicalIO::write(size_t nvalues, const unsigned char* value) {
  if (CONVERT_CAN_UCHAR) {
    if (nvalues * SIZE_CAN_UCHAR <= itsBufferLength) {
      CanonicalConversion::fromLocal(itsBuffer, value, nvalues);
      itsByteIO->write(nvalues * SIZE_CAN_UCHAR, itsBuffer);
    } else {
      char* tempBuffer = new char[nvalues * SIZE_CAN_UCHAR];
      CanonicalConversion::fromLocal(tempBuffer, value, nvalues);
      itsByteIO->write(nvalues * SIZE_CAN_UCHAR, tempBuffer);
      delete[] tempBuffer;
    }
  } else {
    itsByteIO->write(nvalues * sizeof(unsigned char), value);
  }
  return nvalues * SIZE_CAN_UCHAR;
}

size_t CanonicalIO::write(size_t nvalues, const short* value) {
  if (CONVERT_CAN_SHORT) {
    if (nvalues * SIZE_CAN_SHORT <= itsBufferLength) {
      CanonicalConversion::fromLocal(itsBuffer, value, nvalues);
      itsByteIO->write(nvalues * SIZE_CAN_SHORT, itsBuffer);
    } else {
      char* tempBuffer = new char[nvalues * SIZE_CAN_SHORT];
      CanonicalConversion::fromLocal(tempBuffer, value, nvalues);
      itsByteIO->write(nvalues * SIZE_CAN_SHORT, tempBuffer);
      delete[] tempBuffer;
    }
  } else {
    itsByteIO->write(nvalues * sizeof(short), value);
  }
  return nvalues * SIZE_CAN_SHORT;
}

size_t CanonicalIO::write(size_t nvalues, const unsigned short* value) {
  if (CONVERT_CAN_USHORT) {
    if (nvalues * SIZE_CAN_USHORT <= itsBufferLength) {
      CanonicalConversion::fromLocal(itsBuffer, value, nvalues);
      itsByteIO->write(nvalues * SIZE_CAN_USHORT, itsBuffer);
    } else {
      char* tempBuffer = new char[nvalues * SIZE_CAN_USHORT];
      CanonicalConversion::fromLocal(tempBuffer, value, nvalues);
      itsByteIO->write(nvalues * SIZE_CAN_USHORT, tempBuffer);
      delete[] tempBuffer;
    }
  } else {
    itsByteIO->write(nvalues * sizeof(unsigned short), value);
  }
  return nvalues * SIZE_CAN_USHORT;
}

size_t CanonicalIO::write(size_t nvalues, const int* value) {
  if (CONVERT_CAN_INT) {
    if (nvalues * SIZE_CAN_INT <= itsBufferLength) {
      CanonicalConversion::fromLocal(itsBuffer, value, nvalues);
      itsByteIO->write(nvalues * SIZE_CAN_INT, itsBuffer);
    } else {
      char* tempBuffer = new char[nvalues * SIZE_CAN_INT];
      CanonicalConversion::fromLocal(tempBuffer, value, nvalues);
      itsByteIO->write(nvalues * SIZE_CAN_INT, tempBuffer);
      delete[] tempBuffer;
    }
  } else {
    itsByteIO->write(nvalues * sizeof(int), value);
  }
  return nvalues * SIZE_CAN_INT;
}

size_t CanonicalIO::write(size_t nvalues, const unsigned int* value) {
  if (CONVERT_CAN_UINT) {
    if (nvalues * SIZE_CAN_UINT <= itsBufferLength) {
      CanonicalConversion::fromLocal(itsBuffer, value, nvalues);
      itsByteIO->write(nvalues * SIZE_CAN_UINT, itsBuffer);
    } else {
      char* tempBuffer = new char[nvalues * SIZE_CAN_UINT];
      CanonicalConversion::fromLocal(tempBuffer, value, nvalues);
      itsByteIO->write(nvalues * SIZE_CAN_UINT, tempBuffer);
      delete[] tempBuffer;
    }
  } else {
    itsByteIO->write(nvalues * sizeof(unsigned int), value);
  }
  return nvalues * SIZE_CAN_UINT;
}

size_t CanonicalIO::write(size_t nvalues, const int64_t* value) {
  if (CONVERT_CAN_INT64) {
    if (nvalues * SIZE_CAN_INT64 <= itsBufferLength) {
      CanonicalConversion::fromLocal(itsBuffer, value, nvalues);
      itsByteIO->write(nvalues * SIZE_CAN_INT64, itsBuffer);
    } else {
      char* tempBuffer = new char[nvalues * SIZE_CAN_INT64];
      CanonicalConversion::fromLocal(tempBuffer, value, nvalues);
      itsByteIO->write(nvalues * SIZE_CAN_INT64, tempBuffer);
      delete[] tempBuffer;
    }
  } else {
    itsByteIO->write(nvalues * sizeof(int64_t), value);
  }
  return nvalues * SIZE_CAN_INT64;
}

size_t CanonicalIO::write(size_t nvalues, const uint64_t* value) {
  if (CONVERT_CAN_UINT64) {
    if (nvalues * SIZE_CAN_UINT64 <= itsBufferLength) {
      CanonicalConversion::fromLocal(itsBuffer, value, nvalues);
      itsByteIO->write(nvalues * SIZE_CAN_UINT64, itsBuffer);
    } else {
      char* tempBuffer = new char[nvalues * SIZE_CAN_UINT64];
      CanonicalConversion::fromLocal(tempBuffer, value, nvalues);
      itsByteIO->write(nvalues * SIZE_CAN_UINT64, tempBuffer);
      delete[] tempBuffer;
    }
  } else {
    itsByteIO->write(nvalues * sizeof(uint64_t), value);
  }
  return nvalues * SIZE_CAN_UINT64;
}

size_t CanonicalIO::write(size_t nvalues, const float* value) {
  if (CONVERT_CAN_FLOAT) {
    if (nvalues * SIZE_CAN_FLOAT <= itsBufferLength) {
      CanonicalConversion::fromLocal(itsBuffer, value, nvalues);
      itsByteIO->write(nvalues * SIZE_CAN_FLOAT, itsBuffer);
    } else {
      char* tempBuffer = new char[nvalues * SIZE_CAN_FLOAT];
      CanonicalConversion::fromLocal(tempBuffer, value, nvalues);
      itsByteIO->write(nvalues * SIZE_CAN_FLOAT, tempBuffer);
      delete[] tempBuffer;
    }
  } else {
    itsByteIO->write(nvalues * sizeof(float), value);
  }
  return nvalues * SIZE_CAN_FLOAT;
}

size_t CanonicalIO::write(size_t nvalues, const double* value) {
  if (CONVERT_CAN_DOUBLE) {
    if (nvalues * SIZE_CAN_DOUBLE <= itsBufferLength) {
      CanonicalConversion::fromLocal(itsBuffer, value, nvalues);
      itsByteIO->write(nvalues * SIZE_CAN_DOUBLE, itsBuffer);
    } else {
      char* tempBuffer = new char[nvalues * SIZE_CAN_DOUBLE];
      CanonicalConversion::fromLocal(tempBuffer, value, nvalues);
      itsByteIO->write(nvalues * SIZE_CAN_DOUBLE, tempBuffer);
      delete[] tempBuffer;
    }
  } else {
    itsByteIO->write(nvalues * sizeof(double), value);
  }
  return nvalues * SIZE_CAN_DOUBLE;
}

size_t CanonicalIO::write(size_t nvalues, const Complex* value) {
  return TypeIO::write(nvalues, value);
}

size_t CanonicalIO::write(size_t nvalues, const DComplex* value) {
  return TypeIO::write(nvalues, value);
}

size_t CanonicalIO::write(size_t nvalues, const std::string* value) {
  return TypeIO::write(nvalues, value);
}

size_t CanonicalIO::read(size_t nvalues, bool* value) { return TypeIO::read(nvalues, value); }

size_t CanonicalIO::read(size_t nvalues, char* value) {
  if (CONVERT_CAN_CHAR) {
    if (nvalues * SIZE_CAN_CHAR <= itsBufferLength) {
      itsByteIO->read(nvalues * SIZE_CAN_CHAR, itsBuffer);
      CanonicalConversion::toLocal(value, itsBuffer, nvalues);
    } else {
      char* tempBuffer = new char[nvalues * SIZE_CAN_CHAR];
      itsByteIO->read(nvalues * SIZE_CAN_CHAR, tempBuffer);
      CanonicalConversion::toLocal(value, tempBuffer, nvalues);
      delete[] tempBuffer;
    }
  } else {
    itsByteIO->read(nvalues * sizeof(char), value);
  }
  return nvalues * SIZE_CAN_CHAR;
}

size_t CanonicalIO::read(size_t nvalues, unsigned char* value) {
  if (CONVERT_CAN_UCHAR) {
    if (nvalues * SIZE_CAN_UCHAR <= itsBufferLength) {
      itsByteIO->read(nvalues * SIZE_CAN_UCHAR, itsBuffer);
      CanonicalConversion::toLocal(value, itsBuffer, nvalues);
    } else {
      char* tempBuffer = new char[nvalues * SIZE_CAN_UCHAR];
      itsByteIO->read(nvalues * SIZE_CAN_UCHAR, tempBuffer);
      CanonicalConversion::toLocal(value, tempBuffer, nvalues);
      delete[] tempBuffer;
    }
  } else {
    itsByteIO->read(nvalues * sizeof(unsigned char), value);
  }
  return nvalues * SIZE_CAN_UCHAR;
}

size_t CanonicalIO::read(size_t nvalues, short* value) {
  if (CONVERT_CAN_SHORT) {
    if (nvalues * SIZE_CAN_SHORT <= itsBufferLength) {
      itsByteIO->read(nvalues * SIZE_CAN_SHORT, itsBuffer);
      CanonicalConversion::toLocal(value, itsBuffer, nvalues);
    } else {
      char* tempBuffer = new char[nvalues * SIZE_CAN_SHORT];
      itsByteIO->read(nvalues * SIZE_CAN_SHORT, tempBuffer);
      CanonicalConversion::toLocal(value, tempBuffer, nvalues);
      delete[] tempBuffer;
    }
  } else {
    itsByteIO->read(nvalues * sizeof(short), value);
  }
  return nvalues * SIZE_CAN_SHORT;
}

size_t CanonicalIO::read(size_t nvalues, unsigned short* value) {
  if (CONVERT_CAN_USHORT) {
    if (nvalues * SIZE_CAN_USHORT <= itsBufferLength) {
      itsByteIO->read(nvalues * SIZE_CAN_USHORT, itsBuffer);
      CanonicalConversion::toLocal(value, itsBuffer, nvalues);
    } else {
      char* tempBuffer = new char[nvalues * SIZE_CAN_USHORT];
      itsByteIO->read(nvalues * SIZE_CAN_USHORT, tempBuffer);
      CanonicalConversion::toLocal(value, tempBuffer, nvalues);
      delete[] tempBuffer;
    }
  } else {
    itsByteIO->read(nvalues * sizeof(unsigned short), value);
  }
  return nvalues * SIZE_CAN_USHORT;
}

size_t CanonicalIO::read(size_t nvalues, int* value) {
  if (CONVERT_CAN_INT) {
    if (nvalues * SIZE_CAN_INT <= itsBufferLength) {
      itsByteIO->read(nvalues * SIZE_CAN_INT, itsBuffer);
      CanonicalConversion::toLocal(value, itsBuffer, nvalues);
    } else {
      char* tempBuffer = new char[nvalues * SIZE_CAN_INT];
      itsByteIO->read(nvalues * SIZE_CAN_INT, tempBuffer);
      CanonicalConversion::toLocal(value, tempBuffer, nvalues);
      delete[] tempBuffer;
    }
  } else {
    itsByteIO->read(nvalues * sizeof(int), value);
  }
  return nvalues * SIZE_CAN_INT;
}

size_t CanonicalIO::read(size_t nvalues, unsigned int* value) {
  if (CONVERT_CAN_UINT) {
    if (nvalues * SIZE_CAN_UINT <= itsBufferLength) {
      itsByteIO->read(nvalues * SIZE_CAN_UINT, itsBuffer);
      CanonicalConversion::toLocal(value, itsBuffer, nvalues);
    } else {
      char* tempBuffer = new char[nvalues * SIZE_CAN_UINT];
      itsByteIO->read(nvalues * SIZE_CAN_UINT, tempBuffer);
      CanonicalConversion::toLocal(value, tempBuffer, nvalues);
      delete[] tempBuffer;
    }
  } else {
    itsByteIO->read(nvalues * sizeof(unsigned int), value);
  }
  return nvalues * SIZE_CAN_UINT;
}

size_t CanonicalIO::read(size_t nvalues, int64_t* value) {
  if (CONVERT_CAN_INT64) {
    if (nvalues * SIZE_CAN_INT64 <= itsBufferLength) {
      itsByteIO->read(nvalues * SIZE_CAN_INT64, itsBuffer);
      CanonicalConversion::toLocal(value, itsBuffer, nvalues);
    } else {
      char* tempBuffer = new char[nvalues * SIZE_CAN_INT64];
      itsByteIO->read(nvalues * SIZE_CAN_INT64, tempBuffer);
      CanonicalConversion::toLocal(value, tempBuffer, nvalues);
      delete[] tempBuffer;
    }
  } else {
    itsByteIO->read(nvalues * sizeof(int64_t), value);
  }
  return nvalues * SIZE_CAN_INT64;
}

size_t CanonicalIO::read(size_t nvalues, uint64_t* value) {
  if (CONVERT_CAN_UINT64) {
    if (nvalues * SIZE_CAN_UINT64 <= itsBufferLength) {
      itsByteIO->read(nvalues * SIZE_CAN_UINT64, itsBuffer);
      CanonicalConversion::toLocal(value, itsBuffer, nvalues);
    } else {
      char* tempBuffer = new char[nvalues * SIZE_CAN_UINT64];
      itsByteIO->read(nvalues * SIZE_CAN_UINT64, tempBuffer);
      CanonicalConversion::toLocal(value, tempBuffer, nvalues);
      delete[] tempBuffer;
    }
  } else {
    itsByteIO->read(nvalues * sizeof(uint64_t), value);
  }
  return nvalues * SIZE_CAN_UINT64;
}

size_t CanonicalIO::read(size_t nvalues, float* value) {
  if (CONVERT_CAN_FLOAT) {
    if (nvalues * SIZE_CAN_FLOAT <= itsBufferLength) {
      itsByteIO->read(nvalues * SIZE_CAN_FLOAT, itsBuffer);
      CanonicalConversion::toLocal(value, itsBuffer, nvalues);
    } else {
      char* tempBuffer = new char[nvalues * SIZE_CAN_FLOAT];
      itsByteIO->read(nvalues * SIZE_CAN_FLOAT, tempBuffer);
      CanonicalConversion::toLocal(value, tempBuffer, nvalues);
      delete[] tempBuffer;
    }
  } else {
    itsByteIO->read(nvalues * sizeof(float), value);
  }
  return nvalues * SIZE_CAN_FLOAT;
}

size_t CanonicalIO::read(size_t nvalues, double* value) {
  if (CONVERT_CAN_DOUBLE) {
    if (nvalues * SIZE_CAN_DOUBLE <= itsBufferLength) {
      itsByteIO->read(nvalues * SIZE_CAN_DOUBLE, itsBuffer);
      CanonicalConversion::toLocal(value, itsBuffer, nvalues);
    } else {
      char* tempBuffer = new char[nvalues * SIZE_CAN_DOUBLE];
      itsByteIO->read(nvalues * SIZE_CAN_DOUBLE, tempBuffer);
      CanonicalConversion::toLocal(value, tempBuffer, nvalues);
      delete[] tempBuffer;
    }
  } else {
    itsByteIO->read(nvalues * sizeof(double), value);
  }
  return nvalues * SIZE_CAN_DOUBLE;
}

size_t CanonicalIO::read(size_t nvalues, Complex* value) { return TypeIO::read(nvalues, value); }

size_t CanonicalIO::read(size_t nvalues, DComplex* value) { return TypeIO::read(nvalues, value); }

size_t CanonicalIO::read(size_t nvalues, std::string* value) {
  return TypeIO::read(nvalues, value);
}

}  // namespace casacore
