// # FitsKeywordUtil: this defines FitsKeywordUtil
// # Copyright (C) 2002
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

#include <casacore/fits/FITS/FITSSpectralUtil.h>

#include <casacore/casa/Arrays/Vector.h>
#include <casacore/casa/Containers/RecordInterface.h>
#include <casacore/casa/Logging/LogIO.h>
#include <casacore/casa/Logging/LogOrigin.h>
#include <casacore/casa/BasicSL/Constants.h>
#include <casacore/casa/Utilities/Assert.h>
#include <casacore/casa/BasicSL/String.h>
#include <casacore/casa/BasicMath/Math.h>

#include <string>

namespace casacore {  // # NAMESPACE CASACORE - BEGIN

bool FITSSpectralUtil::fromFITSHeader(int &spectralAxis, double &referenceChannel,
                                      double &referenceFrequency, double &deltaFrequency,
                                      Vector<double> &frequencies, MFrequency::Types &refFrame,
                                      MDoppler::Types &velocityPreference, double &restFrequency,
                                      LogIO &logger, const RecordInterface &header, char prefix,
                                      bool oneRelative) {
  bool retval = true;

  // Start out invalid
  spectralAxis = -1;
  frequencies.resize(0);
  referenceChannel = 0;
  referenceFrequency = -1.0;
  deltaFrequency = 0.0;
  restFrequency = -1.0;

  const double offset(oneRelative == true ? 1.0 : 0.0);
  logger << LogOrigin("FITSUtil", "fromFITSHeader", WHERE);

  std::string n_ctype = std::string(1, prefix) + "type";
  std::string n_crval = std::string(1, prefix) + "rval";
  std::string n_crpix = std::string(1, prefix) + "rpix";
  std::string n_cdelt = std::string(1, prefix) + "delt";
  std::string n_cunit = std::string(1, prefix) + "unit";
  int ndim;

  // Verify that the required headers exist and are the right type
  if (!(header.isDefined(n_ctype) && header.dataType(n_ctype) == TpArrayString &&
        header.shape(n_ctype).nelements() == 1 && header.isDefined(n_crval) &&
        header.dataType(n_crval) == TpArrayDouble && header.shape(n_crval).nelements() == 1 &&
        header.isDefined(n_crpix) && header.dataType(n_crpix) == TpArrayDouble &&
        header.shape(n_crpix).nelements() == 1 && header.isDefined(n_cdelt) &&
        header.dataType(n_cdelt) == TpArrayDouble && header.shape(n_cdelt).nelements() == 1 &&
        header.shape(n_cdelt)(0))) {
    logger << LogIO::SEVERE << "One of " << n_ctype << "," << n_crval << "," << n_crpix << "or "
           << n_cdelt << " does not exist or is the wrong type." << LogIO::POST;
    return false;
  }
  bool has_altrval = header.isDefined("altrval") && (header.dataType("altrval") == TpDouble ||
                                                     header.dataType("altrval") == TpFloat);
  bool has_altrpix = header.isDefined("altrpix") && (header.dataType("altrpix") == TpDouble ||
                                                     header.dataType("altrpix") == TpFloat);

  Vector<std::string> ctype, cunit;
  Vector<double> crval, crpix, cdelt;
  header.get(n_ctype, ctype);
  header.get(n_crval, crval);
  header.get(n_crpix, crpix);
  header.get(n_cdelt, cdelt);
  // if possible get also the unit
  if (header.isDefined(n_cunit)) header.get(n_cunit, cunit);

  // naxis might not be consistent with the length of the CTYPEs
  // we need both. use naxis preferentially

  Vector<int> naxis;
  if (header.isDefined("naxis")) {
    header.get("naxis", naxis);
    ndim = naxis.nelements();
  } else {
    ndim = ctype.nelements();
  }

  // Find the spectral axis, if any.

  for (int i = 0; i < ndim; i++) {
    if (StringContains(ctype(i), "FELO") || StringContains(ctype(i), "FREQ") ||
        StringContains(ctype(i), "VELO") || StringContains(ctype(i), "VOPT") ||
        StringContains(ctype(i), "VRAD") || StringContains(ctype(i), "WAVE") ||
        StringContains(ctype(i), "AWAV")) {
      spectralAxis = i;
      break;
    }
  }
  if (spectralAxis < 0) {
    return false;
  }

  int velref = 3;  // Default is optical + topocentric ("OBS")
  if (header.isDefined("velref")) {
    if (header.dataType("velref") != TpInt) {
      logger << LogIO::SEVERE
             << "Illegal type for VELREF"
                ", assuming optical, topocentric"
             << LogIO::POST;
    } else {
      header.get("velref", velref);
    }
  } else {
    if (StringContains(ctype(spectralAxis), "VELO") ||
        StringContains(ctype(spectralAxis), "VRAD")) {
      velref = 259;  // radio + OBS
    }
  }

  // Try to work out OPTICAL/RADIO/. Default to Optical
  std::string type(ctype(spectralAxis).substr(0, 4));
  velocityPreference = MDoppler::OPTICAL;
  if (velref > 256) {
    velocityPreference = MDoppler::RADIO;
  }

  if (header.isDefined("restfreq")) {
    if (header.dataType("restfreq") != TpDouble && header.dataType("restfreq") != TpFloat) {
      logger << LogIO::SEVERE << "Illegal type for RESTFREQ"
             << ", assuming 0.0 - velocity conversions will be impossible" << LogIO::POST;
    } else {
      header.get("restfreq", restFrequency);
    }
  } else if (header.isDefined("restfrq")) {
    if (header.dataType("restfrq") != TpDouble && header.dataType("restfrq") != TpFloat) {
      logger << LogIO::SEVERE << "Illegal type for RESTFRQ"
             << ", assuming 0.0 - velocity conversions will be impossible" << LogIO::POST;
    } else {
      header.get("restfrq", restFrequency);
    }
  } else if (header.isDefined("restwav")) {
    if (header.dataType("restwav") != TpDouble && header.dataType("restwav") != TpFloat) {
      logger << LogIO::SEVERE << "Illegal type for RESTWAV"
             << ", assuming infinity - velocity conversions will be impossible" << LogIO::POST;
    } else {
      double restWavelength;
      header.get("restwav", restWavelength);
      if (restWavelength > 0.) {
        restFrequency = C::c / restWavelength;
      }
    }
  }

  // convert the velocity frame tag in ctype  to a reference frame
  std::string spectralAxisQualifier;
  if (ctype(spectralAxis).length() <= 5) {
    spectralAxisQualifier = "";
  } else {
    spectralAxisQualifier = ctype(spectralAxis).substr(5);
  };

  if (header.isDefined("specsys")) {
    std::string specsys;
    header.get("specsys", specsys);
    if (!FITSSpectralUtil::frameFromSpecsys(refFrame, specsys)) {
      logger << LogIO::WARN << "Illegal value for SPECSYS (" << specsys
             << "), will assume topocentric" << LogIO::POST;
    }
  } else if (!FITSSpectralUtil::frameFromTag(refFrame, spectralAxisQualifier, velref)) {
    if (spectralAxisQualifier == "") {
      if ((velref % 256) >= 0) {
        // no tag and velref is unrecognized
        logger << LogIO::SEVERE << "Illegal value for VELREF(" << velref << ") assuming topocentric"
               << LogIO::POST;
      }
    } else {
      // unrecognized tag
      logger << LogIO::SEVERE << "Unknown spectral reference frame " << spectralAxisQualifier
             << ". Assuming topocentric." << LogIO::POST;
    }
  }

  referenceChannel = crpix(spectralAxis) - offset;

  // ALTRVAL and ALTRPIX are being used in "FREQ" axis mode

  // Get NAXIS if we have it

  // This function returns a vector of frequencies as well as the reference
  // value/pixel, increment etc.  However, this vector is linear in
  // frequency, so offers no more information than the reference value/increment

  // For random group, NAXIS1=0 and then CTYPE1,CRVAL1,CDELT1,CROTA1 are
  // omitted. spectralAxis is determined from ctype string array, so in order
  // to get corresponding naxis, it needs to be shift by 1.
  int nChan = 1;
  if (naxis.nelements() > 0) {
    int naxisoffset = 0;
    if (naxis(0) == 0) naxisoffset = 1;
    nChan = naxis(spectralAxis + naxisoffset);
    AlwaysAssert(nChan >= 1, AipsError);
  }

  const double delt = cdelt(spectralAxis);
  const double rval = crval(spectralAxis);
  const double rpix = crpix(spectralAxis) - offset;
  // determine the unit in the spectral axis, use "m" as default
  std::string unit("m");
  if ((int)cunit.size() > spectralAxis) unit = cunit(spectralAxis);

  if (ctype(spectralAxis).find("FREQ") != std::string::npos) {
    referenceFrequency = rval;
    // HAS ALTRVAL
    if (has_altrval && (restFrequency >= 0.0)) {
      double velo;
      header.get("altrval", velo);
      MDoppler ledop(Quantity(velo, "m/s"), velocityPreference);
      referenceFrequency = MFrequency::fromDoppler(ledop, restFrequency).getValue().getValue();
    }

    // HAS ALTRPIX
    if (has_altrpix) {
      header.get("altrpix", referenceChannel);
    }
    // include one-based offset
    // NB: UVFITS refChan is generally one-based
    referenceChannel -= offset;

    deltaFrequency = delt;
    frequencies.resize(nChan);
    for (int i = 0; i < nChan; i++) {
      frequencies(i) = referenceFrequency + (double(i) - referenceChannel) * delt;
    }

  } else if (StringContains(ctype(spectralAxis), "FELO") ||
             StringContains(ctype(spectralAxis), "VOPT")) {
    if (restFrequency < 0) {
      logger << LogIO::SEVERE
             << "VOPT axis does not have rest frequency "
                "information (RESTFREQ)"
             << LogIO::POST;
      return false;
    } else {
      // Have RESTFREQ
      referenceChannel = rpix;
      switch (velocityPreference) {
        case MDoppler::OPTICAL:
          referenceFrequency = restFrequency / (1.0 + rval / C::c);
          deltaFrequency = -delt * referenceFrequency / (C::c + rval);
          break;
        case MDoppler::RADIO:
          logger << LogIO::SEVERE << "FELO/RADIO is illegal" << LogIO::POST;
          return false;
          break;
        default:
          AlwaysAssert(0, AipsError);  // NOTREACHED
          break;
      }
      frequencies.resize(nChan);
      for (int i = 0; i < nChan; i++) {
        frequencies(i) = referenceFrequency + (double(i) - referenceChannel) * deltaFrequency;
      }
    }
  } else if (StringContains(ctype(spectralAxis), "VELO") ||
             StringContains(ctype(spectralAxis), "VRAD")) {
    if (restFrequency < 0) {
      logger << LogIO::SEVERE
             << "VRAD axis does not have rest frequency "
                "information (RESTFREQ)"
             << LogIO::POST;
      return false;
    } else {  // Have RESTFREQ
      referenceChannel = rpix;
      switch (velocityPreference) {
        case MDoppler::RADIO:
          referenceFrequency = -rval / C::c * restFrequency + restFrequency;
          deltaFrequency = -delt * referenceFrequency / (C::c - rval);
          break;
        case MDoppler::OPTICAL:
          logger << LogIO::SEVERE << "VELO/OPTICAL is not implemented" << LogIO::POST;
          return false;
          break;
        default:
          AlwaysAssert(0, AipsError);  // NOTREACHED
      }
      frequencies.resize(nChan);
      for (int i = 0; i < nChan; i++) {
        frequencies(i) = referenceFrequency + (double(i) - referenceChannel) * deltaFrequency;
      }
    }
  } else if (StringContains(ctype(spectralAxis), "WAVE")) {
    // get the conversion to "m"
    Quantity wavUnit(1.0, Unit(unit));
    wavUnit.convert(Unit("m"));
    double to_m = wavUnit.getValue();

    referenceChannel = rpix;
    if (rval > 0. && rval + delt != 0.) {
      referenceFrequency = C::c / (rval * to_m);
      deltaFrequency = C::c / ((rval + delt) * to_m) - referenceFrequency;
    } else {
      logger << LogIO::SEVERE << "Zero or negative wavelength as CRVAL." << LogIO::POST;
      return false;
    }
    frequencies.resize(nChan);
    for (int i = 0; i < nChan; i++) {
      double wl = rval + (double(i) - referenceChannel) * delt;
      if (wl > 0.) {
        frequencies(i) = C::c / (wl * to_m);
      } else {
        logger << LogIO::SEVERE << "Zero or negative wavelength at pixel " << i << LogIO::POST;
        return false;
      }
    }
  } else if (StringContains(ctype(spectralAxis), "AWAV")) {
    Quantity wavUnit(1.0, Unit(unit));
    wavUnit.convert(Unit("m"));
    double to_m = wavUnit.getValue();
    referenceChannel = rpix;
    if (rval > 0. && rval + delt != 0.) {
      referenceFrequency = C::c / (rval * to_m * refractiveIndex(rval * to_m * 1E6));
      deltaFrequency = C::c / ((rval + delt) * to_m * refractiveIndex((rval + delt) * to_m * 1E6)) -
                       referenceFrequency;
    } else {
      logger << LogIO::SEVERE << "Zero or negative wavelength as CRVAL." << LogIO::POST;
      return false;
    }
    frequencies.resize(nChan);
    for (int i = 0; i < nChan; i++) {
      double wl = rval + (double(i) - referenceChannel) * delt;
      if (wl > 0.) {
        frequencies(i) = C::c / (wl * to_m);
      } else {
        logger << LogIO::SEVERE << "Zero or negative wavelength at pixel " << i << LogIO::POST;
        return false;
      }
    }
  } else {
    AlwaysAssert(0, AipsError);  // NOTREACHED
  }

  return retval;
}

bool FITSSpectralUtil::toFITSHeader(std::string &ctype, double &crval, double &cdelt, double &crpix,
                                    std::string &cunit, bool &haveAlt, double &altrval,
                                    double &altrpix, int &velref, double &restfreq,
                                    std::string &specsys, LogIO &logger, double refFrequency,
                                    double refChannel, double freqIncrement,
                                    MFrequency::Types referenceFrame, bool preferVelocity,
                                    MDoppler::Types velocityPreference, bool preferWavelength,
                                    bool airWavelength, bool useDeprecatedCtypes) {
  // Dummy defaults
  ctype = "";
  crval = cdelt = crpix = 0.0;
  haveAlt = false;
  altrval = altrpix = 0.0;
  velref = 0;
  specsys = "";

  logger << LogOrigin("FITSUtil", "toFITSHeader", WHERE);

  if (preferVelocity && preferWavelength) {
    logger << LogIO::SEVERE
           << "Cannot produce FITS header for velocity AND wavelength. You have to choose one."
           << LogIO::POST;
    return false;
  }

  // Calculate the velocity related things first

  std::string ctypetag = "";
  if (restfreq > 0.0) {
    haveAlt = true;
    // the following call to tagFromFrame is deprecated, better use SPECSYS
    if (!FITSSpectralUtil::tagFromFrame(ctypetag, velref, referenceFrame)) {
      logger << LogIO::NORMAL << "Cannot turn spectral type# " << int(referenceFrame)
             << " into a AIPS-standard FITS spectral frame." << LogIO::POST;
    }
    switch (velocityPreference) {
      case MDoppler::OPTICAL:
        break;  // NOTHING
      case MDoppler::RADIO:
        velref += 256;
        break;
      default:
        velref += 256;
        logger << LogIO::WARN << "Can only handle OPTICAL and RADIO velocities. Using RADIO"
               << LogIO::POST;
        break;
    }

    if (!FITSSpectralUtil::specsysFromFrame(specsys, referenceFrame)) {
      if (!specsys.empty()) {  // i.e. if specsys is not undefined
        logger << LogIO::WARN << "Cannot turn spectral type# " << int(referenceFrame)
               << " into a FITS SPECSYS keyword. Will use \"" << specsys << "\" instead."
               << LogIO::POST;
      } else {  // make sure also velref is not written if specsys is undefined
        haveAlt = false;
      }
    }
  }

  // Calculate velocity quantities
  double refVelocity(0.0), velocityIncrement(0.0);
  if (haveAlt) {
    if (velref < 256) {
      // OPTICAL
      refVelocity = -C::c * (1.0 - restfreq / refFrequency);
      velocityIncrement = -C::c * (1.0 - restfreq / (refFrequency + freqIncrement)) - refVelocity;
    } else {
      // RADIO
      refVelocity = -C::c * (refFrequency / restfreq - 1.0);
      velocityIncrement = -C::c * ((refFrequency + freqIncrement) / restfreq - 1.0) - refVelocity;
    }
  }

  if (preferWavelength) {
    // axis is supposed to be linear in wavelength
    if (refFrequency <= 0. || refFrequency + freqIncrement == 0.) {
      logger << LogIO::SEVERE << "Zero or negative reference frequency." << LogIO::POST;
      return false;
    }
    if (airWavelength) {
      // use air wavelength
      ctype = "AWAV";
      crval = roundDouble(C::c / refFrequency / refractiveIndex(C::c / refFrequency * 1E6), 12);
      cdelt = roundDouble(C::c / (refFrequency + freqIncrement) /
                                  refractiveIndex(C::c / (refFrequency + freqIncrement) * 1E6) -
                              crval,
                          12);
      crpix = refChannel;
    } else {
      // use vacuum wavelength
      ctype = "WAVE";
      crval = roundDouble(C::c / refFrequency, 12);
      cdelt = roundDouble(C::c / (refFrequency + freqIncrement) - crval, 12);
      crpix = refChannel;
    }
    // set the wavelength unit:
    //            crval >= 0.1m:     "m"
    // 0.1m     > crval >= 0.1e-03m: "mm"  <-- ALMA wavelength range
    // 0.1e-03m > crval >= 1.0e-06m: "um"
    // 1.0e-06m > crval:             "nm"
    if (crval >= 0.1) {
      cunit = "m";
    } else if ((0.1 > crval) && (crval >= 0.1e-03)) {
      crval *= 1.0e+03;
      cdelt *= 1.0e+03;
      cunit = "mm";
    } else if ((0.1e-03 > crval) && (crval >= 1.0e-06)) {
      crval *= 1.0e+06;
      cdelt *= 1.0e+06;
      cunit = "um";
    } else if (1.0e-06 > crval) {
      crval *= 1.0e+09;
      cdelt *= 1.0e+09;
      cunit = "nm";
    }
  } else if (!haveAlt || !preferVelocity) {
    // FREQ is primary
    ctype = "FREQ";
    crval = refFrequency;
    cdelt = freqIncrement;
    crpix = refChannel;
    if (haveAlt) {
      altrval = refVelocity;
      altrpix = crpix;
    }
  } else {
    // Velocity of some type is primary
    if (velref < 256) {
      // Optical
      if (useDeprecatedCtypes) {
        ctype = "FELO" + ctypetag;  // deprecated, non-standard FITS
      } else {
        ctype = "VOPT";
      }
    } else {
      // Radio
      if (useDeprecatedCtypes) {
        ctype = "VELO" + ctypetag;  // deprecated, non-standard FITS
      } else {
        ctype = "VRAD";
      }
    }
    crval = refVelocity;
    cdelt = velocityIncrement;
    crpix = refChannel;
    // Always have ALT* because we fundamentally work in terms of
    // frequencies.
    altrval = refFrequency;
    altrpix = crpix;
  }

  return true;
}

bool FITSSpectralUtil::frameFromTag(MFrequency::Types &refFrame, const std::string &tag,
                                    int velref) {
  std::string theTag;
  for (unsigned int i = 0; i < tag.length(); i++) {
    if (tag[i] != '-' && tag[i] != ' ') {
      theTag += tag[i];
    }
  }
  // Try to work out LSR/OBS/HEL/...
  bool result = true;
  refFrame = MFrequency::TOPO;  // The default
  if (theTag == "LSR" || theTag == "LSRK") {
    // the tag "LSRK" was generate by tagFromFrame until June of 2000
    // it is supported here in case any FITS files with that tag survive.
    // Greisen, Paper III indicates that "LSR" should be associated with
    // LSRK.  Prior to June of 2000, this code associated it with LSR
    // (now known as LSRD).
    // No attempt is made to distinquish that difference by this code
    // since there doesn't seem to be any way to do so.
    refFrame = MFrequency::LSRK;
  } else if (theTag == "HEL") {
    refFrame = MFrequency::BARY;
  } else if (theTag == "OBS") {
    refFrame = MFrequency::TOPO;
  } else if (theTag == "LSD") {
    // "LSD" is the tag described in Greisen, Paper III and it is written
    // by tagFromFrame for lack of anything better.  As described above,
    // prior to June of 2000, LSRD was associated with FITS "LSR", apparently
    // in error.
    refFrame = MFrequency::LSRD;
  } else if (theTag == "GEO") {
    refFrame = MFrequency::GEO;
  } else if (theTag == "SOU" || theTag == "REST") {
    // "SOU" is the tag described in Greisen, Paper III and it is written
    // by tagFromFrame for lack of anything better.  "REST" was used
    // prior to June of 2000.
    refFrame = MFrequency::REST;
  } else if (theTag == "GAL") {
    refFrame = MFrequency::GALACTO;
  } else if (theTag == "") {
    // See if we can get it from the velref value
    // Prior to June of 2000, case 1 was associated with LSR, apparently
    // in error. Case 4 is now LSRD (formerly LSR).
    if (velref >= 0) {
      switch (velref % 256) {
        case 1:
          refFrame = MFrequency::LSRK;
          break;
        case 2:
          refFrame = MFrequency::BARY;
          break;
        case 3:
          refFrame = MFrequency::TOPO;
          break;
        case 4:
          refFrame = MFrequency::LSRD;
          break;
        case 5:
          refFrame = MFrequency::GEO;
          break;
        case 6:
          refFrame = MFrequency::REST;
          break;
        case 7:
          refFrame = MFrequency::GALACTO;
          break;
        default:
          result = false;
          // empty tag, illegal velref
      }
    } else {
      result = false;
      // empty tag, no velref
    }
  } else {
    result = false;
  }
  return result;
}

bool FITSSpectralUtil::tagFromFrame(std::string &tag, int &velref, MFrequency::Types refFrame) {
  bool result = true;
  switch (refFrame) {
    case MFrequency::LSRK:
      tag = "-LSR";
      velref = 1;
      break;
    case MFrequency::BARY:
      tag = "-HEL";
      velref = 2;
      break;
    case MFrequency::TOPO:
      tag = "-OBS";
      velref = 3;
      break;
    case MFrequency::LSRD:
      tag = "-LSD";
      velref = 4;
      break;
    case MFrequency::GEO:
      tag = "-GEO";
      velref = 5;
      break;
    case MFrequency::REST:
      tag = "-SOU";
      velref = 6;
      break;
    case MFrequency::GALACTO:
      tag = "-GAL";
      velref = 7;
      break;
    default:
      tag = "-OBS";
      velref = 3;
      result = false;
  }
  return result;
}

bool FITSSpectralUtil::specsysFromFrame(std::string &specsys, MFrequency::Types refFrame) {
  bool result = true;
  switch (refFrame) {
    case MFrequency::LSRK:
      specsys = "LSRK";
      break;
    case MFrequency::BARY:
      specsys = "BARYCENT";
      break;
    case MFrequency::LSRD:
      specsys = "LSRD";
      break;
    case MFrequency::GEO:
      specsys = "GEOCENTR";
      break;
    case MFrequency::REST:
      specsys = "SOURCE";
      break;
    case MFrequency::GALACTO:
      specsys = "GALACTOC";
      break;
    case MFrequency::LGROUP:
      specsys = "LOCALGRP";
      break;
    case MFrequency::CMB:
      specsys = "CMBDIPOL";
      break;
    case MFrequency::TOPO:
      specsys = "TOPOCENT";
      break;
    case MFrequency::Undefined:
    default:
      specsys = "";
      result = false;
  }
  return result;
}
bool FITSSpectralUtil::frameFromSpecsys(MFrequency::Types &refFrame, std::string &specsys) {
  bool result = true;
  if (specsys == "LSRK") {
    refFrame = MFrequency::LSRK;
  } else if (specsys == "BARYCENT") {
    refFrame = MFrequency::BARY;
  } else if (specsys == "LSRD") {
    refFrame = MFrequency::LSRD;
  } else if (specsys == "GEOCENTR") {
    refFrame = MFrequency::GEO;
  } else if (specsys == "SOURCE") {
    refFrame = MFrequency::REST;
  } else if (specsys == "GALACTOC") {
    refFrame = MFrequency::GALACTO;
  } else if (specsys == "LOCALGRP") {
    refFrame = MFrequency::LGROUP;
  } else if (specsys == "CMBDIPOL") {
    refFrame = MFrequency::CMB;
  } else if (specsys == "TOPOCENT") {
    refFrame = MFrequency::TOPO;
  } else {
    refFrame = MFrequency::Undefined;
    result = false;
  }
  return result;
}

double FITSSpectralUtil::refractiveIndex(const double &lambda_um) {
  double lambda2 = lambda_um * lambda_um;
  // based on Greisen et al., 2006, A&A, 464, 746
  double nOfLambda = 1.;
  if (lambda2 > 0.) {
    nOfLambda = 1. + 1E-6 * (287.6155 + 1.62887 / lambda2 + 0.01360 / lambda2 / lambda2);
  }
  // cout << "ref index " << nOfLambda << endl;
  return nOfLambda;
}

}  // namespace casacore
