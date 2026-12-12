// # MCDoppler.cc: MDoppler conversion routines
// # Copyright (C) 1995,1996,1997,1998,2000,2018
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
#include <casacore/measures/Measures/MCDoppler.h>

#include <string>

namespace casacore {  // # NAMESPACE CASACORE - BEGIN

// # Statics
unsigned int MCDoppler::ToRef_p[N_Routes][3] = {
    {MDoppler::RADIO, MDoppler::RATIO, 0}, {MDoppler::Z, MDoppler::RATIO, 0},
    {MDoppler::BETA, MDoppler::RATIO, 0},  {MDoppler::GAMMA, MDoppler::RATIO, 0},
    {MDoppler::RATIO, MDoppler::RADIO, 0}, {MDoppler::RATIO, MDoppler::Z, 0},
    {MDoppler::RATIO, MDoppler::BETA, 0},  {MDoppler::RATIO, MDoppler::GAMMA, 0}};
unsigned int MCDoppler::FromTo_p[MDoppler::N_Types][MDoppler::N_Types];
std::once_flag MCDoppler::theirInitOnceFlag;

// # Constructors
MCDoppler::MCDoppler() { std::call_once(theirInitOnceFlag, doFillState); }

// # Destructor
MCDoppler::~MCDoppler() { clearConvert(); }

// # Operators

// # Member functions

void MCDoppler::getConvert(MConvertBase &mc, const MRBase &inref, const MRBase &outref) {
  int iin = inref.getType();
  int iout = outref.getType();
  int tmp;
  while (iin != iout) {
    tmp = FromTo_p[iin][iout];
    iin = ToRef_p[tmp][1];
    mc.addMethod(tmp);
    initConvert(tmp, mc);
  }
}

void MCDoppler::clearConvert() {}

// # Conversion routines
void MCDoppler::initConvert(unsigned int which, MConvertBase &mc) {
  if (false) initConvert(which, mc);  // Stop warning

  switch (which) {
    default:
      break;
  }
}

void MCDoppler::doConvert(MeasValue &in, MRBase &inref, MRBase &outref, const MConvertBase &mc) {
  doConvert(*(MVDoppler *)&in, inref, outref, mc);
}

void MCDoppler::doConvert(MVDoppler &in, MRBase &inref, MRBase &outref, const MConvertBase &mc) {
  if (false) {
    inref.getType();
    outref.getType();
  }  // to stop warning

  double t = (double)in;

  for (int i = 0; i < mc.nMethod(); i++) {
    switch (mc.getMethod(i)) {
      case RADIO_RATIO:
        t = 1 - t;
        break;

      case Z_RATIO:
        t = 1.0 / (t + 1.0);
        break;

      case BETA_RATIO:
        t = sqrt((1.0 - t) / (1.0 + t));
        break;

      case GAMMA_RATIO:
        t = t * (1.0 - sqrt(1.0 - 1.0 / t / t));
        break;

      case RATIO_RADIO:
        t = 1.0 - t;
        break;

      case RATIO_Z:
        t = 1.0 / t - 1.0;
        break;

      case RATIO_BETA:
        t = (1.0 - t * t) / (1.0 + t * t);
        break;

      case RATIO_GAMMA:
        t = (1.0 + t * t) / 2.0 / t;
        break;

      default:
        break;
    }  // switch
    in = t;
  }  // for
}

std::string MCDoppler::showState() {
  std::call_once(theirInitOnceFlag, doFillState);
  return MCBase::showState(MCDoppler::FromTo_p[0], MDoppler::N_Types, MCDoppler::N_Routes,
                           MCDoppler::ToRef_p);
}

void MCDoppler::doFillState() {
  MDoppler::checkMyTypes();
  MCBase::makeState(FromTo_p[0], MDoppler::N_Types, N_Routes, ToRef_p);
}

}  // namespace casacore
