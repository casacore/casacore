// # MCFrequency.cc: MFrequency conversion routines
// # Copyright (C) 1995-1998,2000-2003,2007,2009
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
#include <casacore/casa/BasicSL/Constants.h>
#include <casacore/measures/Measures/MCFrequency.h>
#include <casacore/casa/Quanta/MVPosition.h>
#include <casacore/casa/Quanta/MVDirection.h>
#include <casacore/measures/Measures/Aberration.h>
#include <casacore/measures/Measures/MeasTable.h>

#include <string>

namespace {
inline void updatePosition(double const angle0, double const angle1, casacore::MVPosition &pos) {
  if (angle1 == 0) {
    pos(0) = std::cos(angle0);
    pos(1) = std::sin(angle0);
    pos(2) = 0;
  } else {
    auto const loc = std::cos(angle1);
    pos(0) = std::cos(angle0) * loc;
    pos(1) = std::sin(angle0) * loc;
    pos(2) = std::sin(angle1);
  }
}
}  // namespace

namespace casacore {  // # NAMESPACE CASACORE - BEGIN

// # Statics
unsigned int MCFrequency::ToRef_p[N_Routes][3] = {
    {MFrequency::LSRD, MFrequency::BARY, 0},    {MFrequency::BARY, MFrequency::LSRD, 0},
    {MFrequency::BARY, MFrequency::GEO, 0},     {MFrequency::GEO, MFrequency::TOPO, 0},
    {MFrequency::GEO, MFrequency::BARY, 0},     {MFrequency::TOPO, MFrequency::GEO, 0},
    {MFrequency::LSRD, MFrequency::GALACTO, 0}, {MFrequency::GALACTO, MFrequency::LSRD, 0},
    {MFrequency::LSRK, MFrequency::BARY, 0},    {MFrequency::BARY, MFrequency::LSRK, 0},
    {MFrequency::BARY, MFrequency::LGROUP, 0},  {MFrequency::LGROUP, MFrequency::BARY, 0},
    {MFrequency::BARY, MFrequency::CMB, 0},     {MFrequency::CMB, MFrequency::BARY, 0},
    {MFrequency::REST, MFrequency::LSRK, 3},    {MFrequency::LSRK, MFrequency::REST, 3}};
unsigned int MCFrequency::FromTo_p[MFrequency::N_Types][MFrequency::N_Types];
std::once_flag MCFrequency::theirInitOnceFlag;

// # Constructors
MCFrequency::MCFrequency() : MVPOS1(nullptr), MVDIR1(nullptr), ABERFROM(nullptr), ABERTO(nullptr) {
  std::call_once(theirInitOnceFlag, doFillState);
}

// # Destructor
MCFrequency::~MCFrequency() { clearConvert(); }

// # Operators

// # Member functions

void MCFrequency::getConvert(MConvertBase &mc, const MRBase &inref, const MRBase &outref) {
  int iin = inref.getType();
  int iout = outref.getType();
  int tmp;
  while (iin != iout) {
    if (iin == MFrequency::Undefined || iout == MFrequency::Undefined)
      throw(AipsError("Transformations to/from frame \"Undefined\" are not possible."));

    tmp = FromTo_p[iin][iout];
    iin = ToRef_p[tmp][1];
    mc.addMethod(tmp);
    initConvert(tmp, mc);
  }
}

void MCFrequency::clearConvert() {
  delete MVPOS1;
  MVPOS1 = nullptr;
  delete MVDIR1;
  MVDIR1 = nullptr;
  delete ABERFROM;
  ABERFROM = nullptr;
  delete ABERTO;
  ABERTO = nullptr;
}

// # Conversion routines
void MCFrequency::initConvert(unsigned int which, MConvertBase &mc) {
  if (false) initConvert(which, mc);  // Stop warning

  if (!MVPOS1) MVPOS1 = new MVPosition();
  if (!MVDIR1) MVDIR1 = new MVDirection();

  switch (which) {
    case BARY_GEO:
      if (ABERFROM) delete ABERFROM;
      ABERFROM = new Aberration(Aberration::STANDARD);
      mc.addFrameType(MeasFrame::EPOCH);
      mc.addFrameType(MeasFrame::DIRECTION);
      break;

    case GEO_BARY:
      if (ABERTO) delete ABERTO;
      ABERTO = new Aberration(Aberration::STANDARD);
      mc.addFrameType(MeasFrame::EPOCH);
      mc.addFrameType(MeasFrame::DIRECTION);
      break;

    case LSRD_BARY:
    case BARY_LSRD:
    case LSRD_GALACTO:
    case GALACTO_LSRD:
    case LSRK_BARY:
    case BARY_LSRK:
    case LGROUP_BARY:
    case BARY_LGROUP:
    case CMB_BARY:
    case BARY_CMB:
      mc.addFrameType(MeasFrame::DIRECTION);
      break;

    case GEO_TOPO:
    case TOPO_GEO:
      mc.addFrameType(MeasFrame::EPOCH);
      mc.addFrameType(MeasFrame::DIRECTION);
      mc.addFrameType(MeasFrame::POSITION);
      break;

    case REST_LSRK:
    case LSRK_REST:
      mc.addFrameType(MeasFrame::DIRECTION);
      mc.addFrameType(MeasFrame::VELOCITY);
      break;

    default:
      break;
  }
}

void MCFrequency::doConvert(MeasValue &in, MRBase &inref, MRBase &outref, const MConvertBase &mc) {
  doConvert(*(MVFrequency *)&in, inref, outref, mc);
}

void MCFrequency::doConvert(MVFrequency &in, MRBase &inref, MRBase &outref,
                            const MConvertBase &mc) {
  double g1, g2, g3, lengthE, tdbTime;

  for (int i = 0; i < mc.nMethod(); i++) {
    switch (mc.getMethod(i)) {
      case LSRD_BARY: {
        auto const vel = MeasTable::velocityLSR(0);
        if (vel.nelements() == 3) {
          MVPOS1->putVector(vel);
        } else {
          *MVPOS1 = MVPosition(vel);
        }
        MFrequency::Ref::frameDirection(outref, inref).getJ2000(*MVDIR1);
        g1 = (*MVPOS1 * *MVDIR1) / C::c;
        g2 = in.getValue();
        in = g2 * sqrt((1 + g1) / (1 - g1));
      } break;

      case BARY_LSRD: {
        auto const vel = MeasTable::velocityLSR(0);
        if (vel.nelements() == 3) {
          MVPOS1->putVector(vel);
        } else {
          *MVPOS1 = MVPosition(vel);
        }
        MFrequency::Ref::frameDirection(inref, outref).getJ2000(*MVDIR1);
        g1 = (*MVPOS1 * *MVDIR1) / C::c;
        g2 = in.getValue();
        in = g2 * sqrt((1 - g1) / (1 + g1));
      } break;

      case BARY_GEO: {
        MFrequency::Ref::frameEpoch(outref, inref).getTDB(tdbTime);
        *MVPOS1 = ABERFROM->operator()(tdbTime);
        MFrequency::Ref::frameDirection(outref, inref).getJ2000(*MVDIR1);
        g1 = *MVPOS1 * *MVDIR1;
        g2 = in.getValue();
        in = g2 * sqrt((1 + g1) / (1 - g1));
      } break;

      case GEO_TOPO: {
        MFrequency::Ref::frameEpoch(outref, inref).getLASTr(g1);
        MFrequency::Ref::framePosition(outref, inref).getRadius(lengthE);
        MFrequency::Ref::frameEpoch(outref, inref).getTDB(tdbTime);
        MFrequency::Ref::framePosition(outref, inref).getLat(g3);
        g2 = MeasTable::diurnalAber(lengthE, tdbTime);
        // *MVPOS1 = MVDirection(C::pi_2 + g1, 0.0);
        updatePosition(M_PI_2 + g1, 0.0, *MVPOS1);
        MVPOS1->readjust(g2 * cos(g3));
        MFrequency::Ref::frameDirection(outref, inref).getApp(*MVDIR1);
        g1 = *MVPOS1 * *MVDIR1;
        g2 = in.getValue();
        in = g2 * sqrt((1 + g1) / (1 - g1));
      } break;

      case GEO_BARY: {
        MFrequency::Ref::frameEpoch(inref, outref).getTDB(tdbTime);
        *MVPOS1 = ABERTO->operator()(tdbTime);
        MFrequency::Ref::frameDirection(outref, inref).getJ2000(*MVDIR1);
        g1 = *MVPOS1 * *MVDIR1;
        g2 = in.getValue();
        in = g2 * sqrt((1 - g1) / (1 + g1));
      } break;

      case TOPO_GEO: {
        MFrequency::Ref::frameEpoch(inref, outref).getLASTr(g1);
        MFrequency::Ref::framePosition(inref, outref).getRadius(lengthE);
        MFrequency::Ref::frameEpoch(inref, outref).getTDB(tdbTime);
        MFrequency::Ref::framePosition(inref, outref).getLat(g3);
        g2 = MeasTable::diurnalAber(lengthE, tdbTime);
        // *MVPOS1 = MVDirection(C::pi_2 + g1, 0.0);
        updatePosition(M_PI_2 + g1, 0.0, *MVPOS1);
        MVPOS1->readjust(g2 * cos(g3));
        MFrequency::Ref::frameDirection(outref, inref).getApp(*MVDIR1);
        g1 = *MVPOS1 * *MVDIR1;
        g2 = in.getValue();
        in = g2 * sqrt((1 - g1) / (1 + g1));
      } break;

      case LSRD_GALACTO: {
        auto const &vel = MeasTable::velocityLSRGal(0);
        if (vel.nelements() == 3) {
          MVPOS1->putVector(vel);
        } else {
          *MVPOS1 = MVPosition(vel);
        }
        MFrequency::Ref::frameDirection(inref, outref).getJ2000(*MVDIR1);
        g1 = (*MVPOS1 * *MVDIR1) / C::c;
        g2 = in.getValue();
        in = g2 * sqrt((1 - g1) / (1 + g1));
      } break;

      case GALACTO_LSRD: {
        auto const &vel = MeasTable::velocityLSRGal(0);
        if (vel.nelements() == 3) {
          MVPOS1->putVector(vel);
        } else {
          *MVPOS1 = MVPosition(vel);
        }
        MFrequency::Ref::frameDirection(outref, inref).getJ2000(*MVDIR1);
        g1 = (*MVPOS1 * *MVDIR1) / C::c;
        g2 = in.getValue();
        in = g2 * sqrt((1 + g1) / (1 - g1));
      } break;

      case LSRK_BARY: {
        auto const &vel = MeasTable::velocityLSRK(0);
        if (vel.nelements() == 3) {
          MVPOS1->putVector(vel);
        } else {
          *MVPOS1 = MVPosition(vel);
        }
        MFrequency::Ref::frameDirection(outref, inref).getJ2000(*MVDIR1);
        g1 = (*MVPOS1 * *MVDIR1) / C::c;
        g2 = in.getValue();
        in = g2 * sqrt((1 + g1) / (1 - g1));
      } break;

      case BARY_LSRK: {
        auto const &vel = MeasTable::velocityLSRK(0);
        if (vel.nelements() == 3) {
          MVPOS1->putVector(vel);
        } else {
          *MVPOS1 = MVPosition(vel);
        }
        MFrequency::Ref::frameDirection(inref, outref).getJ2000(*MVDIR1);
        g1 = (*MVPOS1 * *MVDIR1) / C::c;
        g2 = in.getValue();
        in = g2 * sqrt((1 - g1) / (1 + g1));
      } break;

      case LGROUP_BARY: {
        auto const &vel = MeasTable::velocityLGROUP(0);
        if (vel.nelements() == 3) {
          MVPOS1->putVector(vel);
        } else {
          *MVPOS1 = MVPosition(vel);
        }
        MFrequency::Ref::frameDirection(outref, inref).getJ2000(*MVDIR1);
        g1 = (*MVPOS1 * *MVDIR1) / C::c;
        g2 = in.getValue();
        in = g2 * sqrt((1 + g1) / (1 - g1));
      } break;

      case BARY_LGROUP: {
        auto const &vel = MeasTable::velocityLGROUP(0);
        if (vel.nelements() == 3) {
          MVPOS1->putVector(vel);
        } else {
          *MVPOS1 = MVPosition(vel);
        }
        MFrequency::Ref::frameDirection(inref, outref).getJ2000(*MVDIR1);
        g1 = (*MVPOS1 * *MVDIR1) / C::c;
        g2 = in.getValue();
        in = g2 * sqrt((1 - g1) / (1 + g1));
      } break;

      case CMB_BARY: {
        auto const &vel = MeasTable::velocityCMB(0);
        if (vel.nelements() == 3) {
          MVPOS1->putVector(vel);
        } else {
          *MVPOS1 = MVPosition(vel);
        }
        MFrequency::Ref::frameDirection(outref, inref).getJ2000(*MVDIR1);
        g1 = (*MVPOS1 * *MVDIR1) / C::c;
        g2 = in.getValue();
        in = g2 * sqrt((1 + g1) / (1 - g1));
      } break;

      case BARY_CMB: {
        auto const &vel = MeasTable::velocityCMB(0);
        if (vel.nelements() == 3) {
          MVPOS1->putVector(vel);
        } else {
          *MVPOS1 = MVPosition(vel);
        }
        MFrequency::Ref::frameDirection(inref, outref).getJ2000(*MVDIR1);
        g1 = (*MVPOS1 * *MVDIR1) / C::c;
        g2 = in.getValue();
        in = g2 * sqrt((1 - g1) / (1 + g1));
      } break;

      case REST_LSRK:
        MFrequency::Ref::frameRadialVelocity(inref, outref).getLSR(g1);
        MFrequency::Ref::frameDirection(inref, outref).getJ2000(*MVDIR1);
        g1 /= C::c;
        g2 = in.getValue();
        in = g2 * sqrt((1 - g1) / (1 + g1));
        break;

      case LSRK_REST:
        MFrequency::Ref::frameRadialVelocity(inref, outref).getLSR(g1);
        MFrequency::Ref::frameDirection(inref, outref).getJ2000(*MVDIR1);
        g1 /= C::c;
        g2 = in.getValue();
        in = g2 * sqrt((1 + g1) / (1 - g1));
        break;

      default:
        break;
    }  // switch
  }  // for
}

std::string MCFrequency::showState() {
  std::call_once(theirInitOnceFlag, doFillState);
  return MCBase::showState(MCFrequency::FromTo_p[0], MFrequency::N_Types, MCFrequency::N_Routes,
                           MCFrequency::ToRef_p);
}

void MCFrequency::doFillState() {
  MFrequency::checkMyTypes();
  MCBase::makeState(FromTo_p[0], MFrequency::N_Types, N_Routes, ToRef_p);
}

}  // namespace casacore
