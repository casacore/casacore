// # MSFeedColumns.cc:  provides easy access to MeasurementSet columns
// # Copyright (C) 1996,1999,2000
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

#include <casacore/ms/MeasurementSets/MSFeedColumns.h>
#include <casacore/ms/MeasurementSets/MSFeed.h>
#include <casacore/tables/Tables/TableDesc.h>
#include <casacore/tables/Tables/TableRecord.h>
#include <casacore/tables/Tables/ColDescSet.h>

#include <string>

namespace casacore {  // # NAMESPACE CASACORE - BEGIN

MSFeedColumns::MSFeedColumns() {}

MSFeedColumns::MSFeedColumns(const MSFeed& msFeed) { attach(msFeed); }

MSFeedColumns::~MSFeedColumns() {}

void MSFeedColumns::attach(const MSFeed& msFeed) {
  antennaId_p.attach(msFeed, MSFeed::columnName(MSFeed::ANTENNA_ID));
  beamId_p.attach(msFeed, MSFeed::columnName(MSFeed::BEAM_ID));
  beamOffset_p.attach(msFeed, MSFeed::columnName(MSFeed::BEAM_OFFSET));
  feedId_p.attach(msFeed, MSFeed::columnName(MSFeed::FEED_ID));
  interval_p.attach(msFeed, MSFeed::columnName(MSFeed::INTERVAL));
  numReceptors_p.attach(msFeed, MSFeed::columnName(MSFeed::NUM_RECEPTORS));
  polResponse_p.attach(msFeed, MSFeed::columnName(MSFeed::POL_RESPONSE));
  polarizationType_p.attach(msFeed, MSFeed::columnName(MSFeed::POLARIZATION_TYPE));
  position_p.attach(msFeed, MSFeed::columnName(MSFeed::POSITION));
  receptorAngle_p.attach(msFeed, MSFeed::columnName(MSFeed::RECEPTOR_ANGLE));
  spectralWindowId_p.attach(msFeed, MSFeed::columnName(MSFeed::SPECTRAL_WINDOW_ID));
  time_p.attach(msFeed, MSFeed::columnName(MSFeed::TIME));
  beamOffsetMeas_p.attach(msFeed, MSFeed::columnName(MSFeed::BEAM_OFFSET));
  positionMeas_p.attach(msFeed, MSFeed::columnName(MSFeed::POSITION));
  timeMeas_p.attach(msFeed, MSFeed::columnName(MSFeed::TIME));
  beamOffsetQuant_p.attach(msFeed, MSFeed::columnName(MSFeed::BEAM_OFFSET));
  intervalQuant_p.attach(msFeed, MSFeed::columnName(MSFeed::INTERVAL));
  positionQuant_p.attach(msFeed, MSFeed::columnName(MSFeed::POSITION));
  receptorAngleQuant_p.attach(msFeed, MSFeed::columnName(MSFeed::RECEPTOR_ANGLE));
  timeQuant_p.attach(msFeed, MSFeed::columnName(MSFeed::TIME));
  attachOptionalCols(msFeed);
}

void MSFeedColumns::attachOptionalCols(const MSFeed& msFeed) {
  const ColumnDescSet& cds = msFeed.tableDesc().columnDescSet();
  const std::string& focusLength = MSFeed::columnName(MSFeed::FOCUS_LENGTH);
  if (cds.isDefined(focusLength)) {
    focusLength_p.attach(msFeed, focusLength);
    focusLengthQuant_p.attach(msFeed, focusLength);
  }
  const std::string& phasedFeedId = MSFeed::columnName(MSFeed::PHASED_FEED_ID);
  if (cds.isDefined(phasedFeedId)) phasedFeedId_p.attach(msFeed, phasedFeedId);
}

void MSFeedColumns::setEpochRef(MEpoch::Types ref, bool tableMustBeEmpty) {
  timeMeas_p.setDescRefCode(ref, tableMustBeEmpty);
}

void MSFeedColumns::setDirectionRef(MDirection::Types ref) { beamOffsetMeas_p.setDescRefCode(ref); }

void MSFeedColumns::setPositionRef(MPosition::Types ref) { positionMeas_p.setDescRefCode(ref); }

int64_t MSFeedColumns::matchFeed(Quantum<double>& newTimeQ, Quantum<double>& newIntervalQ,
                                 int antId, int fId, int spwId, const Quantum<double>& timeQ,
                                 const Quantum<double>& intervalQ, int numRec,
                                 const Array<Quantum<double>>& beamOffsetQ,
                                 const Array<std::string>& polType, const Array<Complex>& polResp,
                                 const Array<Quantum<double>>& positionQ,
                                 const Array<Quantum<double>>& receptorAngleQ,
                                 const RowNumbers& ignoreRows,
                                 const Quantum<double>& focusLengthQ) {
  const Unit d("deg");
  const Unit s("s");
  const Unit m("m");

  newTimeQ = newIntervalQ = Quantum<double>(0., s);

  rownr_t r = nrow();
  if (r == 0) return -1;

  const double timeInS = timeQ.getValue(s);
  const double halfIntervalInS = intervalQ.getValue(s) / 2.;
  const double pos0InM = positionQ(IPosition(1, 0)).getValue(m);
  const double pos1InM = positionQ(IPosition(1, 1)).getValue(m);
  const double pos2InM = positionQ(IPosition(1, 2)).getValue(m);

  // Matching loop
  while (r > 0) {
    r--;
    bool ignore = false;
    for (size_t i = 0; i < ignoreRows.nelements(); ++i) {
      if (ignoreRows[i] == r) {
        ignore = true;
        break;
      }
    }
    if (!ignore) {
      bool fLengthMatches = false;

      if (focusLengthQuant().isNull() || (focusLengthQ.getFullUnit() == Unit(""))) {
        // one or both MSs do not have the optional FOCUS_LENGTH column: treat as always matching
        fLengthMatches = true;
      } else {
        double fLengthM = focusLengthQ.getValue(m);
        fLengthMatches = (focusLengthQuant()(r).getValue(m) == fLengthM);
      }

      if (antennaId()(r) == antId && feedId()(r) == fId && spectralWindowId()(r) == spwId &&
          numReceptors()(r) == numRec &&
          positionQuant()(r)(IPosition(1, 0)).getValue(m) == pos0InM &&
          positionQuant()(r)(IPosition(1, 1)).getValue(m) == pos1InM &&
          positionQuant()(r)(IPosition(1, 2)).getValue(m) == pos2InM && fLengthMatches) {
        bool matches = true;
        for (int i = 0; i < numRec; ++i) {  // compare all receptors
          if (!(beamOffsetQuant()(r)(IPosition(2, 0, i)).getValue(d) ==
                    beamOffsetQ(IPosition(2, 0, i)).getValue(d) &&
                beamOffsetQuant()(r)(IPosition(2, 1, i)).getValue(d) ==
                    beamOffsetQ(IPosition(2, 1, i)).getValue(d) &&
                polarizationType()(r)(IPosition(1, i)) == polType(IPosition(1, i)) &&
                receptorAngleQuant()(r)(IPosition(1, i)).getValue(d) ==
                    receptorAngleQ(IPosition(1, i)).getValue(d) &&
                allEQ(polResponse()(r), polResp))) {
            matches = false;
            break;
          }
        }
        if (matches) {
          double modHalfIntervalInS = intervalQuant()(r).getValue(s) / 2.;
          if (modHalfIntervalInS ==
              0.) {                     // to accomodate certain misuses of the MS, treat 0 as inf
            modHalfIntervalInS = 5E17;  // the age of the universe, roughly
          }
          if (!(timeQuant()(r).getValue(s) - modHalfIntervalInS <= timeInS - halfIntervalInS &&
                timeQuant()(r).getValue(s) + modHalfIntervalInS >=
                    timeInS + halfIntervalInS)) {  // only difference is the validity time
            newTimeQ = (timeQuant()(r) + timeQ) / 2.;
            double maxTime = std::max(timeQuant()(r).getValue(s) + modHalfIntervalInS,
                                      timeInS + halfIntervalInS);
            newIntervalQ = Quantum<double>(2 * (maxTime - newTimeQ.getValue(s)), s);
          }
          return r;
        }
      }
    }
  }
  return -1;
}

}  // namespace casacore
