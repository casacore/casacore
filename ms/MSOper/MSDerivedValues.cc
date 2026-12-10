// # MSDerivedValues.cc: Calculate values derived from a MS
// # Copyright (C) 1996,1997,1999,2000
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

#include <casacore/ms/MSOper/MSDerivedValues.h>
#include <casacore/ms/MeasurementSets/MSDopplerUtil.h>
#include <casacore/casa/Arrays/ArrayMath.h>
#include <casacore/ms/MeasurementSets/MSColumns.h>
#include <casacore/measures/Measures/VelocityMachine.h>
#include <casacore/casa/Logging/LogMessage.h>
#include <casacore/casa/Logging/LogSink.h>
#include <casacore/casa/Utilities/Assert.h>
#include <casacore/casa/Exceptions/Error.h>

#include <string>

namespace casacore {  // # NAMESPACE CASACORE - BEGIN

MSDerivedValues::MSDerivedValues() { init(); }

MSDerivedValues::MSDerivedValues(const MSDerivedValues& other) { operator=(other); }

MSDerivedValues::~MSDerivedValues() {
  // break reference
  ms_p = MeasurementSet();
}

MSDerivedValues& MSDerivedValues::operator=(const MSDerivedValues& other) {
  antenna_p = other.antenna_p;

  // should copy all data here, for now, just init
  init();

  mount_p = other.mount_p;
  radialVelocityType_p = other.radialVelocityType_p;

  return *this;
}

const Vector<MPosition>& MSDerivedValues::getAntennaPositions() const { return mAntPos_p; }

int MSDerivedValues::setAntennas(const MSAntennaColumns& ac) {
  int nAnt = ac.position().nrow();

  mAntPos_p.resize(nAnt);
  Vector<std::string> mount(nAnt);
  Vector<double> avPos(3);
  avPos = 0;
  for (int ant = 0; ant < nAnt; ant++) {
    mAntPos_p(ant) = ac.positionMeas()(ant);
    mount(ant) = ac.mount()(ant);
    avPos += ac.position()(ant);
  }
  if (nAnt > 0) {
    avPos /= double(nAnt);
    mObsPos_p = mAntPos_p(0);
    mObsPos_p.set(MVPosition(avPos));
    setAntennaMount(mount);
    setAntenna(0);
  }
  return nAnt;
}

MSDerivedValues& MSDerivedValues::setAntennaPositions(const Vector<MPosition>& antPosition) {
  int nAnt = antPosition.nelements();
  AlwaysAssert(nAnt > 0, AipsError);
  mAntPos_p.resize(nAnt);
  mAntPos_p = antPosition;
  Vector<double> avPos(3);
  avPos = 0;
  for (int i = 0; i < nAnt; i++) {
    avPos += mAntPos_p(i).getValue().get();
  }
  avPos /= double(nAnt);
  mObsPos_p = mAntPos_p(0);
  mObsPos_p.set(MVPosition(avPos));
  setAntenna(0);
  return *this;
}

MSDerivedValues& MSDerivedValues::setObservatoryPosition(const MPosition& obsPosition) {
  mObsPos_p = obsPosition;
  setAntenna(-1);
  return *this;
}
MSDerivedValues& MSDerivedValues::setMeasurementSet(const MeasurementSet& ms) {
  ms_p = ms;
  const MSAntennaColumns ac(ms_p.antenna());
  // set antenna mounts and obs position
  setAntennas(ac);
  // set the restFrequency spwid 0, fieldid 0 for now
  setRestFrequency(0, 0);
  // set the frequency type
  const MSSpWindowColumns spc(ms_p.spectralWindow());
  MFrequency refreq0 = spc.refFrequencyMeas()(0);
  MFrequency::Types freqType = MFrequency::castType(refreq0.getRef().getType());
  setFrequencyReference(freqType);

  hasMS_p = true;
  return *this;
}

bool MSDerivedValues::setRestFrequency(const int fieldid, const int spwid, const int whichline) {
  if (hasMS_p) {
    MSDopplerUtil msdoppler(ms_p);
    Vector<double> restFreqVec;
    try {
      msdoppler.dopplerInfo(restFreqVec, spwid, fieldid);
    } catch (...) {
      setRestFrequency(Quantity(0.0, "Hz"));
      return false;
    }

    if ((restFreqVec.nelements() > 0) &&
        (static_cast<unsigned int>(whichline) <= restFreqVec.nelements())) {
      // using  the first

      setRestFrequency(Quantity(restFreqVec[whichline], "Hz"));

      return true;
    } else {
      setRestFrequency(Quantity(0.0, "Hz"));
    }
  }

  return false;
}
MSDerivedValues& MSDerivedValues::setRestFrequency(const Quantity& restfrq) {
  restFreq_p = restfrq;
  return *this;
}

MSDerivedValues& MSDerivedValues::setAntennaMount(const Vector<std::string>& mount) {
  int nAnt = mount.nelements();
  if (nAnt > 0) {
    mount_p.resize(nAnt);
    for (int i = 0; i < nAnt; i++) {
      if (mount(i) == "alt-az" || mount(i) == "ALT-AZ" || mount(i) == "") {
        mount_p(i) = 0;
      } else if (mount(i) == "alt-az+rotator" || mount(i) == "ALT-AZ+ROTATOR") {
        mount_p(i) = 0;
      } else if (mount(i) == "equatorial" || mount(i) == "EQUATORIAL") {
        mount_p(i) = 1;
      } else if (mount(i) == "orbiting" || mount(i) == "ORBITING") {
        mount_p(i) = 2;
      } else if (mount(i) == "x-y" || mount(i) == "X-Y") {
        mount_p(i) = 3;
      } else if (mount(i) == "alt-az+nasmyth-r" || mount(i) == "ALT-AZ+NASMYTH-R") {
        mount_p(i) = 4;
      } else if (mount(i) == "alt-az+nasmyth-l" || mount(i) == "ALT-AZ+NASMYTH-L") {
        mount_p(i) = 5;
      } else if (mount(i) == "alt-az+bwg-r" || mount(i) == "ALT-AZ+BWG-R") {
        mount_p(i) = 6;
      } else if (mount(i) == "alt-az+bwg-l" || mount(i) == "ALT-AZ+BWG-L") {
        mount_p(i) = 7;
      } else {
        mount_p(i) = 8;
      }
    }
  }
  return *this;
}
MSDerivedValues& MSDerivedValues::setEpoch(const MEpoch& time) {
  cUTCToLAST_p.setModel(time);
  fAntFrame_p.resetEpoch(time);
  return *this;
}

MSDerivedValues& MSDerivedValues::setFieldCenter(const MDirection& fieldCenter) {
  cRADecToAzEl_p.setModel(fieldCenter);
  cRADecToHADec_p.setModel(fieldCenter);
  fAntFrame_p.resetDirection(fieldCenter);
  mFieldCenter_p = fieldCenter;
  return *this;
}

MSDerivedValues& MSDerivedValues::setFieldCenter(unsigned int fieldid) {
  if (hasMS_p && (ms_p.field().nrow() > fieldid)) {
    MSColumns msc(ms_p);
    const MDirection dirn = msc.field().phaseDirMeas(fieldid);
    setFieldCenter(dirn);
  } else {
    MDirection dummy;
    setFieldCenter(dummy);
  }

  return *this;
}

MSDerivedValues& MSDerivedValues::setAntenna(int antenna) {
  DebugAssert(antenna >= -1, AipsError);
  DebugAssert(antenna < int(mAntPos_p.nelements()), AipsError);
  // Reset the reference frame used in the conversion machines to be
  // for this antenna.
  if (antenna == -1) {
    fAntFrame_p.resetPosition(mObsPos_p);
  } else {
    fAntFrame_p.resetPosition(mAntPos_p(antenna));
  }
  antenna_p = max(0, antenna);
  return *this;
}

// compute parallactic angle.
double MSDerivedValues::parAngle() {
  DebugAssert(mAntPos_p.nelements() == mount_p.nelements(), AipsError);
  // Calculate Parallactic angle for this UT. To do this we find
  // the AzEl Directions of the phase center and of the (HA,Dec) pole
  // and then calculate the position angle between these two directions.

  // Do conversion. Can use the same conversion machine for
  // all antennas & times since we just change the Frame
  double pa = 0;

  if (mount_p(antenna_p) == 0 || mount_p(antenna_p) == 4 || mount_p(antenna_p) == 5 ||
      mount_p(antenna_p) == 6 || mount_p(antenna_p) == 7) {
    // Now we can do the conversions using the machines
    mRADecInAzEl_p = cRADecToAzEl_p();
    mHADecPoleInAzEl_p = cHADecToAzEl_p();

    // Get the parallactic angle
    pa = mRADecInAzEl_p.getValue().positionAngle(mHADecPoleInAzEl_p.getValue());

    if (mount_p(antenna_p) == 4) {
      // Right-handed Nasmyth
      pa += mRADecInAzEl_p.getAngle().getValue()[1];
    } else if (mount_p(antenna_p) == 5) {
      // Left-handed Nasmyth
      pa -= mRADecInAzEl_p.getAngle().getValue()[1];
    } else if (mount_p(antenna_p) == 6) {
      pa += mRADecInAzEl_p.getAngle().getValue()[1] - mRADecInAzEl_p.getAngle().getValue()[0];
    } else if (mount_p(antenna_p) == 7) {
      pa -= mRADecInAzEl_p.getAngle().getValue()[1] - mRADecInAzEl_p.getAngle().getValue()[0];
    }

    // pa_p(iant)+= receptorAngle_p(iant);
    // #if (iant==0)
    // #  cout<<"Antenna "<<iant<<" at time: "<<MVTime(mEpoch.getValue())<<
    // #  " has PA = "<<pa_p(iant)*57.28<<std::endl;

  } else if (mount_p(antenna_p) == 3) {
    double ha = cRADecToHADec_p().getValue().get()(0);
    double dec = cRADecToHADec_p().getValue().get()(1);
    pa = atan2(-cos(ha), -sin(ha) * sin(dec));
  } else if (mount_p(antenna_p) == 1) {
    // nothing to do for equatorial mounts, pa is always 0
  } else {
    LogMessage message(LogOrigin("MSDerivedValues", "parAngle"));
    LogSink logSink;
    message.message("unhandled mount type");
    message.priority(LogMessage::WARN);
    logSink.post(message);
  }
  return pa;
}

MRadialVelocity::Types MSDerivedValues::getRadialVelocityType() const {
  return radialVelocityType_p;
}

MSDerivedValues& MSDerivedValues::setVelocityFrame(MRadialVelocity::Types vType) {
  radialVelocityType_p = vType;
  cTOPOToLSR_p.setOut(vType);
  return *this;
}

MSDerivedValues& MSDerivedValues::setVelocityReference(MDoppler::Types dopType) {
  velref_p = MDoppler::Ref(dopType);
  return *this;
}

MSDerivedValues& MSDerivedValues::setFrequencyReference(MFrequency::Types frqType) {
  frqref_p = MFrequency::Ref(frqType);
  return *this;
}

double MSDerivedValues::hourAngle() { return cRADecToHADec_p().getValue().get()(0); }

const MDirection& MSDerivedValues::azel() { return cRADecToAzEl_p(); }

const MEpoch& MSDerivedValues::last() { return cUTCToLAST_p(); }

const MRadialVelocity& MSDerivedValues::obsVel() { return cTOPOToLSR_p(); }

Quantity MSDerivedValues::toFrequency(const Quantity& vel, const Quantity& restFreq) {
  VelocityMachine vm(frqref_p, Unit("GHz"), MVFrequency(restFreq), velref_p, vel.getUnit(),
                     fAntFrame_p);

  return vm.makeFrequency(vel.getValue());
}

Quantity MSDerivedValues::toFrequency(const Quantity& vel) { return toFrequency(vel, restFreq_p); }

Quantity MSDerivedValues::toVelocity(const Quantity& freq, const Quantity& restFreq) {
  VelocityMachine vm(frqref_p, freq.getUnit(), MVFrequency(restFreq), velref_p, Unit("km/s"),
                     fAntFrame_p);

  return vm.makeVelocity(freq.getValue());
}

Quantity MSDerivedValues::toVelocity(const Quantity& freq) { return toVelocity(freq, restFreq_p); }

void MSDerivedValues::init() {
  // Set up the frame for epoch and antenna position. We will
  // adjust this to effect the coordinate transformations
  fAntFrame_p.set(MEpoch(), MPosition(), MDirection());
  MDirection::Ref rHADec(MDirection::HADEC, fAntFrame_p);
  // Make the HADec pole as expressed in HADec. The pole is the default.
  MDirection mHADecPole;
  mHADecPole.set(rHADec);
  // Set up the machines to convert to AzEl, HADec and LAST
  cRADecToAzEl_p.set(MDirection(), MDirection::Ref(MDirection::AZEL, fAntFrame_p));
  cHADecToAzEl_p.set(mHADecPole, MDirection::Ref(MDirection::AZEL, fAntFrame_p));
  cRADecToHADec_p.set(MDirection(), rHADec);
  cUTCToLAST_p.set(MEpoch(), MEpoch::Ref(MEpoch::LAST, fAntFrame_p));
  // set up the velocity conversion with zero velocity in the TOPO/antenna
  // frame. We'll use this to compute the observatory velocity in another
  // frame (often LSR).
  cTOPOToLSR_p.set(MRadialVelocity(MVRadialVelocity(0.0),
                                   MRadialVelocity::Ref(MRadialVelocity::TOPO, fAntFrame_p)),
                   MRadialVelocity::Ref(MRadialVelocity::LSRK));
  radialVelocityType_p = MRadialVelocity::LSRK;
  frqref_p = MFrequency::Ref(MFrequency::LSRK);
  velref_p = MDoppler::Ref(MDoppler::RADIO);
  restFreq_p = Quantity(0.0, "Hz");
  hasMS_p = false;
}

}  // namespace casacore
