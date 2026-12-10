// # FITSTable.h: Simplified interface to FITS tables with Casacore Look and Feel.
// # Copyright (C) 1995,1996,1997,1998,2000,2001,2003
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

#include <casacore/fits/FITS/FITSTable.h>
#include <casacore/fits/FITS/FITSFieldCopier.h>
#include <casacore/casa/Containers/RecordField.h>
#include <casacore/casa/BasicSL/String.h>
#include <casacore/casa/Utilities/Assert.h>
#include <casacore/fits/FITS/fits.h>
#include <casacore/fits/FITS/fitsio.h>
#include <casacore/fits/FITS/hdu.h>
#include <casacore/casa/OS/Path.h>

#include <casacore/casa/Arrays/Array.h>

#include <casacore/casa/sstream.h>

#include <casacore/casa/stdio.h>

#include <string>

namespace casacore {  // # NAMESPACE CASACORE - BEGIN

unsigned int sizeofStringField(const RecordDesc &description, const Record &sizes,
                               unsigned int whichField) {
  int size = FITSTableWriter::DefaultMaxStringSize;
  AlwaysAssert(description.type(whichField) == TpString, AipsError);
  std::string name = description.name(whichField);
  int which = sizes.fieldNumber(name);
  if (which >= 0) {
    sizes.get(which, size);
  }
  return size;
}

FITSTableWriter::FITSTableWriter(FitsOutput *file, const RecordDesc &description,
                                 const Record &maxLengths, unsigned int nrows,
                                 const Record &extraKeywords, const Record &units, bool freeOutput,
                                 const Record &variableShapes)
    : delete_writer_p(freeOutput),
      writer_p(file),
      nrows_written_p(0),
      bintable_p(nullptr),
      row_p(description),
      copiers_p(0) {
  unsigned int nfields = description.nfields();
  int sizeInBytes = 0;
  FitsKeywordList columns;
  unsigned int i;
  unsigned int thisColumn = 1;
  Block<int> fieldMap(nfields, -1);
  Block<int> tdimMap(nfields, -1);
  Block<int> fieldSizes(nfields, 0);
  for (i = 0; i < nfields; i++) {
    const char *comment = nullptr;
    if (description.comment(i) != "") {
      comment = description.comment(i).c_str();
    }
    bool hasVariableShape = (variableShapes.fieldNumber(description.name(i)) >= 0) &&
                            (maxLengths.fieldNumber(description.name(i)) >= 0);
    int size = 1;
    std::string repeat = "1";  // Always write, even for scalars
    std::string code = "X";
    switch (description.type(i)) {
      case TpArrayBool:
        if (hasVariableShape) {
          size = maxLengths.asInt(description.name(i));
        } else {
          size = description.shape(i).product();
        }
        {
          ostringstream buffer;
          buffer << size;
          repeat = buffer.str();
        }
        CASACORE_FALLTHROUGH;
      case TpBool:
        sizeInBytes += size * 1;
        code = "L";
        break;

      case TpArrayUChar:
        if (hasVariableShape) {
          size = maxLengths.asInt(description.name(i));
        } else {
          size = description.shape(i).product();
        }
        {
          ostringstream buffer;
          buffer << size;
          repeat = buffer.str();
        }
        CASACORE_FALLTHROUGH;
      case TpUChar:
        sizeInBytes += size * 1;
        code = "B";
        break;

      case TpArrayShort:
        if (hasVariableShape) {
          size = maxLengths.asInt(description.name(i));
        } else {
          size = description.shape(i).product();
        }
        {
          ostringstream buffer;
          buffer << size;
          repeat = buffer.str();
        }
        CASACORE_FALLTHROUGH;
      case TpShort:
        sizeInBytes += size * 2;
        code = "I";
        break;

      case TpArrayInt:
        if (hasVariableShape) {
          size = maxLengths.asInt(description.name(i));
        } else {
          size = description.shape(i).product();
        }
        {
          ostringstream buffer;
          buffer << size;
          repeat = buffer.str();
        }
        CASACORE_FALLTHROUGH;
      case TpInt:
        sizeInBytes += size * 4;
        code = "J";
        break;

      case TpArrayFloat:
        if (hasVariableShape) {
          size = maxLengths.asInt(description.name(i));
        } else {
          size = description.shape(i).product();
        }
        {
          ostringstream buffer;
          buffer << size;
          repeat = buffer.str();
        }
        CASACORE_FALLTHROUGH;
      case TpFloat:
        sizeInBytes += size * 4;
        code = "E";
        break;

      case TpArrayDouble:
        if (hasVariableShape) {
          size = maxLengths.asInt(description.name(i));
        } else {
          size = description.shape(i).product();
        }
        {
          ostringstream buffer;
          buffer << size;
          repeat = buffer.str();
        }
        CASACORE_FALLTHROUGH;
      case TpDouble:
        sizeInBytes += size * 8;
        code = "D";
        break;

      case TpArrayComplex:
        if (hasVariableShape) {
          size = maxLengths.asInt(description.name(i));
        } else {
          size = description.shape(i).product();
        }
        {
          ostringstream buffer;
          buffer << size;
          repeat = buffer.str();
        }
        CASACORE_FALLTHROUGH;
      case TpComplex:
        sizeInBytes += size * 8;
        code = "C";
        break;

      case TpArrayDComplex:
        if (hasVariableShape) {
          size = maxLengths.asInt(description.name(i));
        } else {
          size = description.shape(i).product();
        }
        {
          ostringstream buffer;
          buffer << size;
          repeat = buffer.str();
        }
        CASACORE_FALLTHROUGH;
      case TpDComplex:
        sizeInBytes += size * 16;
        code = "M";
        break;

      case TpString: {
        unsigned int stringlen = sizeofStringField(description, maxLengths, i);
        sizeInBytes += stringlen;
        ostringstream buffer;
        buffer << stringlen;
        repeat = buffer.str();
        code = "A";
      } break;

      case TpArrayString:
        throw(AipsError("Arrays of strings are not yet supported"));
        break;
      default:
        throw(AipsError("Invalid type"));
    }

    columns.mk(thisColumn, FITS::TTYPE, description.name(i).c_str(), comment);
    columns.mk(thisColumn, FITS::TFORM, (repeat + code).c_str());
    IPosition shape = description.shape(i);
    if (shape.nelements() > 1 && !hasVariableShape) {
      ostringstream buffer;
      buffer << "(";
      for (unsigned int j = 0; j < shape.nelements(); j++) {
        buffer << shape(j);
        if (j != shape.nelements() - 1) {
          buffer << ",";
        }
      }
      buffer << ")";
      std::string s(buffer.str());
      columns.mk(thisColumn, FITS::TDIM, s.c_str());
    }
    // see if there are units for this column
    if (units.isDefined(description.name(i)) && units.dataType(description.name(i)) == TpString) {
      std::string unitString(units.asString(description.name(i)));
      if (unitString != std::string("")) columns.mk(thisColumn, FITS::TUNIT, unitString.c_str());
    }
    fieldMap[i] = thisColumn - 1;
    fieldSizes[i] = size;
    if (hasVariableShape) {
      // add the TDIM column for the previous column
      std::string sampleTdim = variableShapes.asString(description.name(i));
      {
        ostringstream buffer;
        buffer << sampleTdim.length();
        repeat = buffer.str();
        sizeInBytes += sampleTdim.length();
      }
      code = "A";
      char tdimColName[8];
      snprintf(tdimColName, sizeof(tdimColName), "TDIM%03i", thisColumn);
      thisColumn++;
      std::string tdimComment = "Shape of " + description.name(i) + " column.";
      columns.mk(thisColumn, FITS::TTYPE, tdimColName, tdimComment.c_str());
      columns.mk(thisColumn, FITS::TFORM, (repeat + code).c_str());
      tdimMap[i] = thisColumn - 1;
    }
    thisColumn++;
  }

  AlwaysAssert(sizeInBytes > 0, AipsError);

  // OK, now we can start filling in the header
  FitsKeywordList kw;
  kw.mk(FITS::XTENSION, "BINTABLE", "Binary Table Extension");
  kw.mk(FITS::BITPIX, 8, "Character Information");
  kw.mk(FITS::NAXIS, 2, "Two-dimensional table");
  kw.mk(1, FITS::NAXIS, sizeInBytes, "Number of bytes per row");
  kw.mk(2, FITS::NAXIS, int(nrows), "Number of rows");
  kw.mk(FITS::PCOUNT, 0, "No random parameters");
  kw.mk(FITS::GCOUNT, 1, "Only one group");
  kw.mk(FITS::TFIELDS, int(thisColumn - 1), "Number of columns");
  kw.spaces();
  // The following are too specific.
  //    kw.mk(FITS::EXTNAME,"SINGLE DISH","Single Dish FITS convention");
  //    kw.mk(FITS::EXTVER,1,"Version");
  kw.spaces();

  // Write the users keywords next
  unsigned int nkeys = extraKeywords.nfields();
  for (i = 0; i < nkeys; i++) {
    std::string name = extraKeywords.name(i);
    const char *comment = nullptr;
    if (extraKeywords.comment(i) != "") {
      comment = extraKeywords.comment(i).c_str();
    }
    switch (extraKeywords.type(i)) {
      case TpBool: {
        bool val;
        extraKeywords.get(i, val);
        kw.mk(name.c_str(), val, comment);
      } break;
      case TpInt: {
        int val;
        extraKeywords.get(i, val);
        kw.mk(name.c_str(), val, comment);
      } break;
      case TpFloat: {
        float val;
        extraKeywords.get(i, val);
        kw.mk(name.c_str(), val, comment);
      } break;
      case TpDouble: {
        double val;
        extraKeywords.get(i, val);
        kw.mk(name.c_str(), val, comment);
      } break;
      case TpComplex: {
        Complex val;
        extraKeywords.get(i, val);
        kw.mk(name.c_str(), val.real(), val.imag(), comment);
      } break;
      case TpDComplex: {
        DComplex val;
        extraKeywords.get(i, val);
        kw.mk(name.c_str(), val.real(), val.imag(), comment);
      } break;
      case TpString: {
        std::string val;
        extraKeywords.get(i, val);
        kw.mk(name.c_str(), val.c_str(), comment);
      } break;
      default:
        throw(AipsError("Invalid type"));
        break;
    }
  }
  kw.spaces();

  // Now add in the column keywords
  FitsKeyword *k;
  columns.first();
  while (columns.next()) {
    k = new FitsKeyword(*columns.curr());
    kw.insert(*k);
  }
  kw.spaces();
  kw.end();

  bintable_p = new BinaryTableExtension(kw);

  AlwaysAssert(!bintable_p->err(), AipsError);
  bintable_p->write_hdr(*writer_p);

  // OK, now we can attach the copiers. We could make a template function
  // for this to avoid replicating code.
  copiers_p.resize(nfields);
  for (i = 0; i < nfields; i++) {
    int whichField = fieldMap[i];
    int whichTdim = tdimMap[i];
    switch (description.type(i)) {
      case TpBool: {
        RORecordFieldPtr<bool> *rptr = new RORecordFieldPtr<bool>(row_p, i);
        FitsField<FitsLogical> *fptr = new FitsField<FitsLogical>;
        bintable_p->bind(whichField, *fptr);
        copiers_p[i] = new ScalarFITSFieldCopier<bool, FitsLogical>(rptr, fptr);
      } break;
      case TpUChar: {
        RORecordFieldPtr<unsigned char> *rptr = new RORecordFieldPtr<unsigned char>(row_p, i);
        FitsField<unsigned char> *fptr = new FitsField<unsigned char>;
        bintable_p->bind(whichField, *fptr);
        copiers_p[i] = new ScalarFITSFieldCopier<unsigned char, unsigned char>(rptr, fptr);
      } break;
      case TpShort: {
        RORecordFieldPtr<short> *rptr = new RORecordFieldPtr<short>(row_p, i);
        FitsField<short> *fptr = new FitsField<short>;
        bintable_p->bind(whichField, *fptr);
        copiers_p[i] = new ScalarFITSFieldCopier<short, short>(rptr, fptr);
      } break;
      case TpInt: {
        RORecordFieldPtr<int> *rptr = new RORecordFieldPtr<int>(row_p, i);
        FitsField<FitsLong> *fptr = new FitsField<FitsLong>;
        bintable_p->bind(whichField, *fptr);
        copiers_p[i] = new ScalarFITSFieldCopier<int, FitsLong>(rptr, fptr);
      } break;
      case TpFloat: {
        RORecordFieldPtr<float> *rptr = new RORecordFieldPtr<float>(row_p, i);
        FitsField<float> *fptr = new FitsField<float>;
        bintable_p->bind(whichField, *fptr);
        copiers_p[i] = new ScalarFITSFieldCopier<float, float>(rptr, fptr);
      } break;
      case TpDouble: {
        RORecordFieldPtr<double> *rptr = new RORecordFieldPtr<double>(row_p, i);
        FitsField<double> *fptr = new FitsField<double>;
        bintable_p->bind(whichField, *fptr);
        copiers_p[i] = new ScalarFITSFieldCopier<double, double>(rptr, fptr);
      } break;
      case TpComplex: {
        RORecordFieldPtr<Complex> *rptr = new RORecordFieldPtr<Complex>(row_p, i);
        FitsField<Complex> *fptr = new FitsField<Complex>;
        bintable_p->bind(whichField, *fptr);
        copiers_p[i] = new ScalarFITSFieldCopier<Complex, Complex>(rptr, fptr);
      } break;
      case TpDComplex: {
        RORecordFieldPtr<DComplex> *rptr = new RORecordFieldPtr<DComplex>(row_p, i);
        FitsField<DComplex> *fptr = new FitsField<DComplex>;
        bintable_p->bind(whichField, *fptr);
        copiers_p[i] = new ScalarFITSFieldCopier<DComplex, DComplex>(rptr, fptr);
      } break;
      case TpString: {
        RORecordFieldPtr<std::string> *rptr = new RORecordFieldPtr<std::string>(row_p, i);
        FitsField<char> *fptr = new FitsField<char>(sizeofStringField(description, maxLengths, i));
        bintable_p->bind(whichField, *fptr);
        copiers_p[i] = new StringFITSFieldCopier(rptr, fptr);
      } break;
      case TpArrayBool: {
        RORecordFieldPtr<Array<bool>> *rptr = new RORecordFieldPtr<Array<bool>>(row_p, i);
        FitsField<FitsLogical> *fptr = new FitsField<FitsLogical>(fieldSizes[i]);
        bintable_p->bind(whichField, *fptr);
        if (whichTdim >= 0) {
          FitsField<char> *tdirptr =
              new FitsField<char>(variableShapes.asString(description.name(i)).length());
          bintable_p->bind(whichTdim, *tdirptr);
          copiers_p[i] = new VariableArrayFITSFieldCopier<bool, FitsLogical>(rptr, fptr, tdirptr);
        } else {
          copiers_p[i] = new ArrayFITSFieldCopier<bool, FitsLogical>(rptr, fptr);
        }
      } break;
      case TpArrayUChar: {
        RORecordFieldPtr<Array<unsigned char>> *rptr =
            new RORecordFieldPtr<Array<unsigned char>>(row_p, i);
        FitsField<unsigned char> *fptr = new FitsField<unsigned char>(fieldSizes[i]);
        bintable_p->bind(whichField, *fptr);
        if (whichTdim >= 0) {
          FitsField<char> *tdirptr =
              new FitsField<char>(variableShapes.asString(description.name(i)).length());
          bintable_p->bind(whichTdim, *tdirptr);
          copiers_p[i] =
              new VariableArrayFITSFieldCopier<unsigned char, unsigned char>(rptr, fptr, tdirptr);
        } else {
          copiers_p[i] = new ArrayFITSFieldCopier<unsigned char, unsigned char>(rptr, fptr);
        }
      } break;
      case TpArrayShort: {
        RORecordFieldPtr<Array<short>> *rptr = new RORecordFieldPtr<Array<short>>(row_p, i);
        FitsField<short> *fptr = new FitsField<short>(fieldSizes[i]);
        bintable_p->bind(whichField, *fptr);
        if (whichTdim >= 0) {
          FitsField<char> *tdirptr =
              new FitsField<char>(variableShapes.asString(description.name(i)).length());
          bintable_p->bind(whichTdim, *tdirptr);
          copiers_p[i] = new VariableArrayFITSFieldCopier<short, short>(rptr, fptr, tdirptr);
        } else {
          copiers_p[i] = new ArrayFITSFieldCopier<short, short>(rptr, fptr);
        }
      } break;
      case TpArrayInt: {
        RORecordFieldPtr<Array<int>> *rptr = new RORecordFieldPtr<Array<int>>(row_p, i);
        FitsField<FitsLong> *fptr = new FitsField<FitsLong>(fieldSizes[i]);
        bintable_p->bind(whichField, *fptr);
        if (whichTdim >= 0) {
          FitsField<char> *tdirptr =
              new FitsField<char>(variableShapes.asString(description.name(i)).length());
          bintable_p->bind(whichTdim, *tdirptr);
          copiers_p[i] = new VariableArrayFITSFieldCopier<int, FitsLong>(rptr, fptr, tdirptr);
        } else {
          copiers_p[i] = new ArrayFITSFieldCopier<int, FitsLong>(rptr, fptr);
        }
      } break;
      case TpArrayFloat: {
        RORecordFieldPtr<Array<float>> *rptr = new RORecordFieldPtr<Array<float>>(row_p, i);
        FitsField<float> *fptr = new FitsField<float>(fieldSizes[i]);
        bintable_p->bind(whichField, *fptr);
        if (whichTdim >= 0) {
          FitsField<char> *tdirptr =
              new FitsField<char>(variableShapes.asString(description.name(i)).length());
          bintable_p->bind(whichTdim, *tdirptr);
          copiers_p[i] = new VariableArrayFITSFieldCopier<float, float>(rptr, fptr, tdirptr);
        } else {
          copiers_p[i] = new ArrayFITSFieldCopier<float, float>(rptr, fptr);
        }
      } break;
      case TpArrayDouble: {
        RORecordFieldPtr<Array<double>> *rptr = new RORecordFieldPtr<Array<double>>(row_p, i);
        FitsField<double> *fptr = new FitsField<double>(fieldSizes[i]);
        bintable_p->bind(whichField, *fptr);
        if (whichTdim >= 0) {
          FitsField<char> *tdirptr =
              new FitsField<char>(variableShapes.asString(description.name(i)).length());
          bintable_p->bind(whichTdim, *tdirptr);
          copiers_p[i] = new VariableArrayFITSFieldCopier<double, double>(rptr, fptr, tdirptr);
        } else {
          copiers_p[i] = new ArrayFITSFieldCopier<double, double>(rptr, fptr);
        }
      } break;
      case TpArrayComplex: {
        RORecordFieldPtr<Array<Complex>> *rptr = new RORecordFieldPtr<Array<Complex>>(row_p, i);
        FitsField<Complex> *fptr = new FitsField<Complex>(fieldSizes[i]);
        bintable_p->bind(whichField, *fptr);
        if (whichTdim >= 0) {
          FitsField<char> *tdirptr =
              new FitsField<char>(variableShapes.asString(description.name(i)).length());
          bintable_p->bind(whichTdim, *tdirptr);
          copiers_p[i] = new VariableArrayFITSFieldCopier<Complex, Complex>(rptr, fptr, tdirptr);
        } else {
          copiers_p[i] = new ArrayFITSFieldCopier<Complex, Complex>(rptr, fptr);
        }
      } break;
      case TpArrayDComplex: {
        RORecordFieldPtr<Array<DComplex>> *rptr = new RORecordFieldPtr<Array<DComplex>>(row_p, i);
        FitsField<DComplex> *fptr = new FitsField<DComplex>(fieldSizes[i]);
        bintable_p->bind(whichField, *fptr);
        if (whichTdim >= 0) {
          FitsField<char> *tdirptr =
              new FitsField<char>(variableShapes.asString(description.name(i)).length());
          bintable_p->bind(whichTdim, *tdirptr);
          copiers_p[i] = new VariableArrayFITSFieldCopier<DComplex, DComplex>(rptr, fptr, tdirptr);
        } else {
          copiers_p[i] = new ArrayFITSFieldCopier<DComplex, DComplex>(rptr, fptr);
        }
      } break;
      default:
        AlwaysAssert(0, AipsError);
    }
    AlwaysAssert(copiers_p[i], AipsError);
  }
}

FITSTableWriter::~FITSTableWriter() {
  if (delete_writer_p) {
    delete writer_p;
  }
  unsigned int nfields = row_p.description().nfields();
  for (unsigned int i = 0; i < nfields; i++) {
    delete copiers_p[i];
  }
  copiers_p.resize(0);
  delete bintable_p;
}

void FITSTableWriter::write() {
  unsigned int nfields = row_p.description().nfields();
  bintable_p->set_next(1);
  for (unsigned int i = 0; i < nfields; i++) {
    copiers_p[i]->copyToFITS();
  }
  bintable_p->write(*writer_p);
}

FitsOutput *FITSTableWriter::makeWriter(const std::string &fileName) {
  const char *name = Path(fileName).expandedName().c_str();
  FitsOutput *file = new FitsOutput(name, FITS::Disk);
  FitsKeywordList st;

  st.mk(FITS::SIMPLE, true, "Standard FITS format");
  st.mk(FITS::BITPIX, 8, "Character Information");
  st.mk(FITS::NAXIS, 0, "No image data array present");
  st.mk(FITS::EXTEND, true, "Extension exists");
  st.spaces();
  st.comment("The first data is in the HDU following this one");
  st.spaces();
  st.end();
  PrimaryArray<unsigned char> hdu1(st);
  hdu1.write_hdr(*file);

  return file;
}

}  // namespace casacore
