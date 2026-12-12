// # NewMSSimulator.cc:  this defines NewMSSimulator, which simulates a MeasurementSet
// # Copyright (C) 1995-2009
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
#include <casacore/ms/MSOper/NewMSSimulator.h>
#include <casacore/ms/MSOper/MSDerivedValues.h>
#include <casacore/ms/MeasurementSets/MeasurementSet.h>
#include <casacore/ms/MeasurementSets/MSColumns.h>
#include <casacore/casa/Logging/LogIO.h>
#include <casacore/casa/Containers/Record.h>
#include <casacore/tables/Tables/SetupNewTab.h>
#include <casacore/tables/Tables/ScalarColumn.h>
#include <casacore/tables/Tables/ArrayColumn.h>
#include <casacore/tables/Tables/TableDesc.h>
#include <casacore/tables/Tables/ScaColDesc.h>
#include <casacore/tables/Tables/TableRecord.h>
#include <casacore/tables/DataMan/StManAipsIO.h>
#include <casacore/tables/DataMan/IncrementalStMan.h>
#include <casacore/tables/DataMan/StandardStMan.h>
#include <casacore/tables/DataMan/TiledColumnStMan.h>
#include <casacore/tables/DataMan/TiledShapeStMan.h>
#include <casacore/tables/DataMan/TiledDataStMan.h>
#include <casacore/tables/DataMan/TiledStManAccessor.h>
#include <casacore/tables/DataMan/TiledDataStManAccessor.h>
#include <casacore/casa/BasicSL/Constants.h>
#include <casacore/casa/BasicMath/Random.h>
#include <casacore/casa/Arrays/ArrayMath.h>
#include <casacore/casa/Arrays/Cube.h>
#include <casacore/casa/Arrays/MatrixMath.h>
#include <casacore/casa/Arrays/ArrayLogical.h>
#include <casacore/casa/Arrays/Slice.h>
#include <casacore/measures/Measures/Stokes.h>
#include <casacore/measures/Measures/MeasFrame.h>
#include <casacore/casa/Quanta/MVuvw.h>
#include <casacore/casa/Quanta/MVDirection.h>
#include <casacore/casa/Quanta/MVAngle.h>
#include <casacore/casa/Quanta/MVTime.h>
#include <casacore/measures/Measures/MeasTable.h>
#include <casacore/measures/Measures/MBaseline.h>
#include <casacore/measures/Measures/MCBaseline.h>
#include <casacore/measures/Measures/Muvw.h>
#include <casacore/measures/Measures/MEpoch.h>
#include <casacore/measures/Measures/MCPosition.h>
#include <casacore/measures/Measures/MPosition.h>
#include <casacore/measures/Measures/MDirection.h>
#include <casacore/measures/Measures/MeasConvert.h>
#include <casacore/measures/Measures/MeasData.h>
#include <casacore/measures/Measures/MFrequency.h>
#include <casacore/measures/Measures.h>
#include <casacore/casa/Utilities/Assert.h>
#include <casacore/casa/Arrays/ArrayUtil.h>
#include <casacore/casa/Arrays/Slicer.h>
#include <casacore/casa/iostream.h>
#include <casacore/casa/fstream.h>
#include <casacore/casa/sstream.h>
#include <casacore/ms/MeasurementSets/MSTileLayout.h>
#include <casacore/scimath/Mathematics/RigidVector.h>
#include <casacore/scimath/Mathematics/SquareMatrix.h>

#include <string>

// temporary to get access to beam_offsets
#include <casacore/ms/MeasurementSets/MSIter.h>
//

namespace casacore {  // # NAMESPACE CASACORE - BEGIN

const unsigned int nCat = 6;  // Number of Flag categories

const std::string sigmaCol = "sigmaHyperColumn";
const std::string dataCol = "dataHyperColumn";
const std::string scratchDataCol = "scratchDataHyperColumn";
const std::string flagCol = "flagHyperColumn";

const std::string sigmaTileId = "SIGMA_HYPERCUBE_ID";
const std::string dataTileId = "DATA_HYPERCUBE_ID";
const std::string scratchDataTileId = "SCRATCH_DATA_HYPERCUBE_ID";
const std::string flagTileId = "FLAG_CATEGORY_HYPERCUBE_ID";

// a but ugly solution to use the feed table parser of MSIter
// to extract antennaMounts and BeamOffsets.
struct MSFeedParameterExtractor : protected MSIter {
  MSFeedParameterExtractor(const MeasurementSet& ms) {
    msc_p.reset(new MSColumns(ms));
    msc_p->antenna().mount().getColumn(antennaMounts_p, true);
    checkFeed_p = true;
    setFeedInfo();
  }
  // Return a string mount identifier for each antenna
  using MSIter::antennaMounts;

  // Return a cube containing pairs of coordinate offset for each receptor
  // of each feed (values are in radians, coordinate system is fixed with
  // antenna and is the same as used to define the BEAM_OFFSET parameter
  // in the feed table). The cube axes are receptor, antenna, feed.
  using MSIter::getBeamOffsets;

  // true if all elements of the cube returned by getBeamOffsets are zero
  using MSIter::allBeamOffsetsZero;
};
//

void NewMSSimulator::defaults() {
  fractionBlockageLimit_p = 1e-6;
  elevationLimit_p = Quantity(8.0, "deg");
  autoCorrelationWt_p = 1.0;
  telescope_p = "Unknown";
  qIntegrationTime_p = Quantity(10.0, "s");
  useHourAngle_p = true;
  Quantity today;
  MVTime::read(today, "today");
  mRefTime_p = MEpoch(today, MEpoch::UTC);
}

NewMSSimulator::NewMSSimulator(const std::string& MSName)
    : dataAcc_p(), scratchDataAcc_p(), sigmaAcc_p(), flagAcc_p(), maxData_p(2e9) {
  LogIO os(LogOrigin("NewMSSimulator", "NewMSSimulator<const String& MSName)", WHERE));

  defaults();

  // make MS with standard columns
  TableDesc msDesc(MS::requiredTableDesc());

  // Add other columns, including the scratch columns
  MS::addColumnToDesc(msDesc, MS::DATA, 2);
  MS::addColumnToDesc(msDesc, MS::MODEL_DATA, 2);
  MS::addColumnToDesc(msDesc, MS::CORRECTED_DATA, 2);

  // Add index columns for tiling. We use three tiles: data, sigma, and flag.
  // Some of these contain more than one column
  /*
  msDesc.addColumn(ScalarColumnDesc<int>(dataTileId,
                                         "Index for Data tiling"));
  msDesc.addColumn(ScalarColumnDesc<int>(scratchDataTileId,
                                         "Index for Scratch Data tiling"));
  msDesc.addColumn(ScalarColumnDesc<int>(sigmaTileId,
                                         "Index for Sigma tiling"));
  msDesc.addColumn(ScalarColumnDesc<int>(flagTileId,
                                         "Index for Flag Category tiling"));
  */
  // setup hypercolumns for the data/flag/flag_catagory/sigma & weight columns.
  {
    Vector<std::string> dataCols(1);
    dataCols(0) = MeasurementSet::columnName(MeasurementSet::DATA);
    const Vector<std::string> coordCols(0);
    const Vector<std::string> idCols(1, dataTileId);
    // msDesc.defineHypercolumn(dataCol, 3, dataCols, coordCols, idCols);
    msDesc.defineHypercolumn(dataCol, 3, dataCols);
  }
  {
    Vector<std::string> dataCols(1);
    dataCols(0) = MeasurementSet::columnName(MeasurementSet::FLAG);
    const Vector<std::string> coordCols(0);
    const Vector<std::string> idCols(1, dataTileId);
    // msDesc.defineHypercolumn(dataCol, 3, dataCols, coordCols, idCols);
    msDesc.defineHypercolumn("FlagColumn", 3, dataCols);
  }
  {
    Vector<std::string> dataCols(1);
    dataCols(0) = MeasurementSet::columnName(MeasurementSet::MODEL_DATA);
    const Vector<std::string> coordCols(0);
    const Vector<std::string> idCols(1, scratchDataTileId);
    //    msDesc.defineHypercolumn(scratchDataCol, 3, dataCols, coordCols, idCols);
    msDesc.defineHypercolumn("ModelDataColumn", 3, dataCols);
  }
  {
    Vector<std::string> dataCols(1);
    dataCols(0) = MeasurementSet::columnName(MeasurementSet::CORRECTED_DATA);
    const Vector<std::string> coordCols(0);
    const Vector<std::string> idCols(1, scratchDataTileId);
    // msDesc.defineHypercolumn(scratchDataCol, 3, dataCols, coordCols, idCols);
    msDesc.defineHypercolumn("CorrectedDataColumn", 3, dataCols);
  }

  {
    Vector<std::string> dataCols(1);
    dataCols(0) = MeasurementSet::columnName(MeasurementSet::SIGMA);
    const Vector<std::string> coordCols(0);
    const Vector<std::string> idCols(1, sigmaTileId);
    // msDesc.defineHypercolumn(sigmaCol, 2, dataCols, coordCols, idCols);
    msDesc.defineHypercolumn("SigmaColumn", 2, dataCols);
  }
  {
    Vector<std::string> dataCols(1);
    dataCols(0) = MeasurementSet::columnName(MeasurementSet::WEIGHT);
    const Vector<std::string> coordCols(0);
    const Vector<std::string> idCols(1, sigmaTileId);
    // msDesc.defineHypercolumn(sigmaCol, 2, dataCols, coordCols, idCols);
    msDesc.defineHypercolumn("WeightColumn", 2, dataCols);
  }

  {
    Vector<std::string> dataCols(1);
    dataCols(0) = MeasurementSet::columnName(MeasurementSet::FLAG_CATEGORY);
    const Vector<std::string> coordCols(0);
    const Vector<std::string> idCols(1, flagTileId);
    //    msDesc.defineHypercolumn(flagCol, 4, dataCols, coordCols, idCols);
    msDesc.defineHypercolumn(flagCol, 4, dataCols);
  }

  SetupNewTable newMS(MSName, msDesc, Table::New);

  // Set the default Storage Manager to be the Incr one
  {
    IncrementalStMan incrStMan("ismdata");
    newMS.bindAll(incrStMan, true);
  }

  // Bind ANTENNA1, and ANTENNA2 to the standardStMan
  // as they may change sufficiently frequently to make the
  // incremental storage manager inefficient for these columns.

  {
    StandardStMan ssm(32768);
    newMS.bindColumn(MS::columnName(MS::ANTENNA1), ssm);
    newMS.bindColumn(MS::columnName(MS::ANTENNA2), ssm);
  }

  IPosition tileShape(3, 4, 100, 100);
  // These columns contain the bulk of the data so save them in a tiled way
  {
    TiledShapeStMan dataMan(dataCol, tileShape);
    newMS.bindColumn(MeasurementSet::columnName(MeasurementSet::DATA), dataMan);
  }
  {
    TiledShapeStMan dataMan("FlagColumn", tileShape);
    newMS.bindColumn(MeasurementSet::columnName(MeasurementSet::FLAG), dataMan);
  }
  {
    TiledShapeStMan dataMan("ModelDataColumn", tileShape);
    newMS.bindColumn(MeasurementSet::columnName(MeasurementSet::MODEL_DATA), dataMan);
  }
  {
    TiledShapeStMan dataMan("CorrectedDataColumn", tileShape);
    newMS.bindColumn(MeasurementSet::columnName(MeasurementSet::CORRECTED_DATA), dataMan);
  }
  {
    TiledShapeStMan dataMan("SigmaColumn", IPosition(2, tileShape(0), tileShape(2)));
    newMS.bindColumn(MeasurementSet::columnName(MeasurementSet::SIGMA), dataMan);
  }
  {
    TiledShapeStMan dataMan("WeightColumn", IPosition(2, tileShape(0), tileShape(2)));
    newMS.bindColumn(MeasurementSet::columnName(MeasurementSet::WEIGHT), dataMan);
  }

  {
    TiledShapeStMan dataMan(flagCol, IPosition(4, tileShape(0), tileShape(1), 1, tileShape(2)));
    newMS.bindColumn(MeasurementSet::columnName(MeasurementSet::FLAG_CATEGORY), dataMan);
    // newMS.bindColumn(flagTileId, dataMan);
  }

  // Now we can create the MeasurementSet and add the (empty) subtables
  ms_p.reset(new MeasurementSet(newMS, 0));
  ms_p->createDefaultSubtables(Table::New);

  // add the SOURCE table  [copied from SimpleSimulator]
  TableDesc tdesc;  // = MSSource::requiredTableDesc();
  for (unsigned int i = 1; i <= MSSource::NUMBER_PREDEFINED_COLUMNS; i++) {
    MSSource::addColumnToDesc(tdesc, MSSource::PredefinedColumns(i));
  }
  MSSource::addColumnToDesc(tdesc, MSSourceEnums::REST_FREQUENCY, 1);
  SetupNewTable sourceSetup(ms_p->sourceTableName(), tdesc, Table::New);
  ms_p->rwKeywordSet().defineTable(MS::keywordName(MS::SOURCE), Table(sourceSetup));

  //  // add the STATE table  [copied from SimpleSimulator]
  //  TableDesc tdesc2;
  //  for (uInt i = 1 ; i<=MSState::NUMBER_PREDEFINED_COLUMNS; i++) {
  //    MSState::addColumnToDesc(tdesc2, MSState::PredefinedColumns(i));
  //  }
  //  SetupNewTable stateSetup(ms_p->stateTableName(),tdesc2,Table::New);
  //  ms_p->rwKeywordSet().defineTable(MS::keywordName(MS::STATE),
  //				   Table(stateSetup));
  //

  // intialize the references to the subtables just added
  ms_p->initRefs();
  //
  ms_p->flush();

  // Set the TableInfo
  {
    TableInfo& info(ms_p->tableInfo());
    info.setType(TableInfo::type(TableInfo::MEASUREMENTSET));
    info.setSubType(std::string("simulator"));
    info.readmeAddLine(
        "This is a MeasurementSet Table holding simulated astronomical observations");
  }

  // Now we can make the accessors to be used when adding hypercolumns
  /*
  dataAcc_p = TiledDataStManAccessor(*ms_p, dataCol);
  scratchDataAcc_p = TiledDataStManAccessor(*ms_p, scratchDataCol);
  sigmaAcc_p = TiledDataStManAccessor(*ms_p, sigmaCol);
  flagAcc_p = TiledDataStManAccessor(*ms_p, flagCol);
  */
  // We're done - wasn't that easy?

  dataWritten_p = 0.0;
  hyperCubeID_p = -1;
  lastSpWID_p = -1;
  lastNchan_p = -1;
  hasHyperCubes_p = false;
}

NewMSSimulator::NewMSSimulator(MeasurementSet& theMS)
    : dataAcc_p(), scratchDataAcc_p(), sigmaAcc_p(), flagAcc_p(), maxData_p(2e9) {
  LogIO os(LogOrigin("NewMSSimulator", "NewMSSimulator(MeasurementSet& theMS)", WHERE));

  defaults();

  ms_p.reset(new MeasurementSet(theMS));

  os << "Opening MeasurementSet " << ms_p->tableName() << " with " << ms_p->nrow() << " rows"
     << LogIO::POST;
  dataWritten_p = ms_p->nrow();

  TableDesc td(ms_p->tableDesc());
  if (td.isColumn(dataTileId)) {
    hasHyperCubes_p = true;
    // Now we can make the accessors to be used when adding hypercolumns
    dataAcc_p = TiledDataStManAccessor(*ms_p, dataCol);
    scratchDataAcc_p = TiledDataStManAccessor(*ms_p, scratchDataCol);
    sigmaAcc_p = TiledDataStManAccessor(*ms_p, sigmaCol);
    flagAcc_p = TiledDataStManAccessor(*ms_p, flagCol);

    ScalarColumn<int> hyperCubeIDColumn(*ms_p, dataTileId);
    hyperCubeID_p = max(hyperCubeIDColumn.getColumn());
    os << "   last hyper cube ID = " << hyperCubeID_p << LogIO::POST;
  } else {
    hasHyperCubes_p = false;
  }
  {
    MSColumns msc(*ms_p);
    MSSpWindowColumns& spwc = msc.spectralWindow();
    lastSpWID_p = spwc.nrow();
    lastNchan_p = spwc.chanFreq()(lastSpWID_p - 1).nelements();

    os << "   last spectral window ID = " << lastSpWID_p << LogIO::POST;
  }
}

// Add new hypercubes as the shape changes
void NewMSSimulator::addHyperCubes(const int id, const int nBase, const int nChan,
                                   const int nCorr) {
  Record tileId;
  const unsigned int chanTiles = (nChan + 7) / 8;

  tileId.define(sigmaTileId, static_cast<int>(10 * id));
  sigmaAcc_p.addHypercube(IPosition(2, nCorr, 0), IPosition(2, nCorr, nBase), tileId);

  tileId.define(dataTileId, static_cast<int>(10 * id + 1));
  dataAcc_p.addHypercube(IPosition(3, nCorr, nChan, 0), IPosition(3, nCorr, chanTiles, nBase),
                         tileId);

  tileId.define(scratchDataTileId, static_cast<int>(10 * id + 2));
  scratchDataAcc_p.addHypercube(IPosition(3, nCorr, nChan, 0),
                                IPosition(3, nCorr, chanTiles, nBase), tileId);

  tileId.define(flagTileId, static_cast<int>(10 * id + 3));
  flagAcc_p.addHypercube(IPosition(4, nCorr, nChan, nCat, 0),
                         IPosition(4, nCorr, chanTiles, nCat, nBase), tileId);
}

NewMSSimulator::NewMSSimulator(const NewMSSimulator& mss) { operator=(mss); }

void NewMSSimulator::initAnt(const std::string& telescope, const Vector<double>& x,
                             const Vector<double>& y, const Vector<double>& z,
                             const Vector<double>& dishDiameter, const Vector<double>&,
                             const Vector<std::string>& mount, const Vector<std::string>& name,
                             const Vector<std::string>& padname, const std::string& coordsystem,
                             const MPosition& mRefLocation) {
  LogIO os(LogOrigin("NewMSSimulator", "initAnt()", WHERE));

  telescope_p = telescope;

  int nAnt = x.nelements();

  Vector<double> xx(x.nelements());
  Vector<double> yy(x.nelements());
  Vector<double> zz(x.nelements());
  if (coordsystem == "global") {
    xx = x;
    yy = y;
    zz = z;
    os << "Using global coordinates for the antennas" << LogIO::POST;
  } else if (coordsystem == "local") {
    MVAngle mvLong = mRefLocation.getAngle().getValue()(0);
    MVAngle mvLat = mRefLocation.getAngle().getValue()(1);

    os << "Using local coordinates for the antennas" << std::endl << "Reference position = ";
    os.output().width(13);
    os << mvLong.string(MVAngle::ANGLE, 7);
    os.output().width(14);
    os << mvLat.string(MVAngle::DIG2, 7);
    os << LogIO::POST;
    local2global(xx, yy, zz, mRefLocation, x, y, z);
  } else if (coordsystem == "longlat") {
    os << "Using longitude-latitude coordinates for the antennas" << LogIO::POST;
    longlat2global(xx, yy, zz, mRefLocation, x, y, z);
  } else {
    os << LogIO::SEVERE << "Unknown coordinate system type: " << coordsystem << LogIO::POST;
  }

  Vector<int> antId(nAnt);
  Matrix<double> antXYZ(3, nAnt);

  for (int i = 0; i < nAnt; i++) {
    antXYZ(0, i) = xx(i);
    antXYZ(1, i) = yy(i);
    antXYZ(2, i) = zz(i);
    antId(i) = i;
  }

  MSColumns msc(*ms_p);
  MSAntennaColumns& antc = msc.antenna();
  int numOfAnt = antc.nrow();
  MSAntenna& ant = ms_p->antenna();

  ant.addRow(nAnt);  // make nAnt rows
  Slicer antSlice(IPosition(1, numOfAnt), IPosition(1, numOfAnt + nAnt - 1), IPosition(1, 1),
                  Slicer::endIsLast);
  antc.dishDiameter().putColumnRange(antSlice, dishDiameter);
  antc.mount().putColumnRange(antSlice, mount);
  antc.name().putColumnRange(antSlice, name);
  //  antc.offset().putColumnRange(antSlice,offset);
  antc.position().putColumnRange(antSlice, antXYZ);
  // antc.station().fillColumn("");
  antc.station().putColumnRange(antSlice, padname);
  antc.flagRow().fillColumn(false);
  antc.type().fillColumn("GROUND-BASED");
  os << "Added rows to ANTENNA table" << LogIO::POST;
}

// getAnt(telescope_p, nAnt, xyz_p, diam_p, offset_p, mount_p, antName_p,
//		    coordsystem_p, mRefLocation_p)) {
bool NewMSSimulator::getAnt(std::string& telescope, int& nAnt, Matrix<double>* antXYZ,
                            Vector<double>& antDiam, Vector<double>& /*offset*/,
                            Vector<std::string>& mount, Vector<std::string>& name,
                            Vector<std::string>& padname, std::string& coordsystem,
                            MPosition& mRefLocation) {
  // return already set config info
  LogIO os(LogOrigin("NewMSSimulator", "getAnt()", WHERE));

  MSColumns msc(*ms_p);
  MSAntennaColumns& antc = msc.antenna();
  if (antc.nrow() == 0) {
    os << "Antenna information not yet defined" << LogIO::WARN;
    return false;
  }
  telescope = telescope_p;
  nAnt = antc.nrow();
  if (!antXYZ) antXYZ = new Matrix<double>(3, nAnt);
  antXYZ->resize(3, nAnt);
  antc.position().getColumn(*antXYZ);
  antc.dishDiameter().getColumn(antDiam);
  // antc.offset().getColumn(offset);
  antc.mount().getColumn(mount);
  antc.name().getColumn(name);
  antc.station().getColumn(padname);

  coordsystem = "global";
  MVPosition mvzero(0., 0., 0.);
  MPosition mzero(mvzero, MPosition::ITRF);
  mRefLocation = mzero;

  return true;
}

void NewMSSimulator::local2global(Vector<double>& xGeo, Vector<double>& yGeo, Vector<double>& zGeo,
                                  const MPosition& mRefLocation, const Vector<double>& xLocal,
                                  const Vector<double>& yLocal, const Vector<double>& zLocal) {
  unsigned int nn = xLocal.nelements();
  xGeo.resize(nn);
  yGeo.resize(nn);
  zGeo.resize(nn);

  MPosition::Convert loc2(mRefLocation, MPosition::ITRF);
  MPosition locitrf(loc2());
  Vector<double> xyz = locitrf.get("m").getValue();

  Vector<double> ang = locitrf.getAngle("rad").getValue();
  double d1, d2;
  d1 = ang(0);
  d2 = ang(1);
  double cosLong = cos(d1);
  double sinLong = sin(d1);
  double cosLat = cos(d2);
  double sinLat = sin(d2);

  for (unsigned int i = 0; i < nn; i++) {
    double xG1 = -sinLat * yLocal(i) + cosLat * zLocal(i);
    double yG1 = xLocal(i);

    xGeo(i) = cosLong * xG1 - sinLong * yG1 + xyz(0);
    yGeo(i) = sinLong * xG1 + cosLong * yG1 + xyz(1);

    zGeo(i) = cosLat * yLocal(i) + sinLat * zLocal(i) + xyz(2);
  }
}

void NewMSSimulator::longlat2global(Vector<double>&, Vector<double>&, Vector<double>&,
                                    const MPosition&, const Vector<double>&, const Vector<double>&,
                                    const Vector<double>&) {
  LogIO os(LogOrigin("NewMSSimulator", "longlat2global()", WHERE));
  os << LogIO::SEVERE << "NewMSSimulator::longlat2global not yet implemented" << LogIO::POST;
}

void NewMSSimulator::initFields(const std::string& sourceName, const MDirection& sourceDirection,
                                const std::string& calCode) {
  LogIO os(LogOrigin("MSsimulator", "initFields()", WHERE));

  MSColumns msc(*ms_p);
  MSFieldColumns& fieldc = msc.field();
  int baseFieldID = fieldc.nrow();
  MSSourceColumns& sourcec = msc.source();
  int baseSrcID = sourcec.nrow();

  const double forever = 1.e30;

  //  os << "Creating new field table row for " << sourceName << ", ID "
  //     << baseFieldID << LogIO::POST;

  //  if(!ms_p->source().isNull()){
  //    os << "Creating new source table row for " << sourceName << ", ID "
  //       << baseSrcID << LogIO::DEBUG1;
  //  }

  ms_p->field().addRow(1);  // SINGLE DISH CASE
  fieldc.name().put(baseFieldID, sourceName);
  fieldc.code().put(baseFieldID, calCode);
  fieldc.time().put(baseFieldID, 0.0);
  fieldc.numPoly().put(baseFieldID, 0);
  fieldc.sourceId().put(baseFieldID, baseSrcID);
  Vector<MDirection> direction(1);
  direction(0) = sourceDirection;
  fieldc.delayDirMeasCol().put(baseFieldID, direction);
  fieldc.phaseDirMeasCol().put(baseFieldID, direction);
  fieldc.referenceDirMeasCol().put(baseFieldID, direction);

  ms_p->source().addRow(1);  // SINGLE DISH CASE
  sourcec.name().put(baseSrcID, sourceName);
  sourcec.code().put(baseSrcID, calCode);
  sourcec.timeMeas().put(baseSrcID, mRefTime_p);
  sourcec.interval().put(baseSrcID, forever);
  sourcec.sourceId().put(baseSrcID, baseSrcID);
  sourcec.directionMeas().put(baseSrcID, sourceDirection);
  sourcec.spectralWindowId().put(baseSrcID, -1);
  Vector<double> pmV(2, 0.);
  sourcec.properMotion().put(baseSrcID, pmV);
  sourcec.numLines().put(baseSrcID, 0);
  sourcec.calibrationGroup().put(baseSrcID, 0);
  if (!sourcec.sourceModel().isNull()) {
    // The following commented out code is an example of how to insert component list tables into
    // the sourceModel column
    //     RecordDesc smRecDesc;
    //     smRecDesc.addField("model", TpTable);
    //     TableRecord sm(smRecDesc, RecordInterface::Variable);

    //     // create a dummy table to fill in
    //     TableDesc td("", "1", TableDesc::Scratch);
    //     SetupNewTable newtab("dummyModel", td, Table::New);
    //     Table tab(newtab);
    //     sm.defineTable("model", tab);
    //     // Note: If there actually is a source model, it has to be a Table file on disk.
    //     // A table object for it has to be crated here and put into the TableRecord
    //     // instead of the "tab" above. DP
    //     sourcec.sourceModel().put(baseSrcID, sm);

    // but since we don't have models at the moment, I am removing this column
    ms_p->source().removeColumn("SOURCE_MODEL");
  }

  MSSpWindowColumns& spwc = msc.spectralWindow();
  if (spwc.nrow() > 0) {
    sourcec.numLines().put(baseSrcID, 1);
    sourcec.spectralWindowId().put(baseSrcID, 0);
    Vector<double> rfV(1, spwc.refFrequency()(0));
    sourcec.restFrequency().put(baseSrcID, rfV);
    Vector<std::string> tV(1, "X");
    sourcec.transition().put(baseSrcID, tV);
    Vector<double> svV(1, 0.);
    sourcec.sysvel().put(baseSrcID, svV);
  }
}

bool NewMSSimulator::getFields(int& nField, Vector<std::string>& sourceName,
                               Vector<MDirection>& sourceDirection, Vector<std::string>& calCode) {
  LogIO os(LogOrigin("MSsimulator", "getFields()", WHERE));

  //  os << sourceName_p
  //     << "  " << formatDirection(sourceDirection_p)
  //     << "  " << calCode_p

  MSColumns msc(*ms_p);
  MSFieldColumns& fieldc = msc.field();
  nField = fieldc.nrow();

  sourceName.resize(nField);
  sourceDirection.resize(nField);
  calCode.resize(nField);

  for (int i = 0; i < nField; i++) {
    fieldc.name().get(i, sourceName[i]);
    fieldc.code().get(i, calCode[i]);
    Vector<MDirection> direction;
    fieldc.referenceDirMeasCol().get(i, direction, true);
    // and if theres a varying reference direction per row, we'll just all go
    // merrily off into lala land.
    sourceDirection[i] = direction[0];
  }

  return (nField > 0);
}

std::shared_ptr<MeasurementSet> NewMSSimulator::getMs() const { return ms_p; }

void NewMSSimulator::initSpWindows(const std::string& spWindowName, const int& nChan,
                                   const Quantity& startFreq, const Quantity& freqInc,
                                   const Quantity&, const MFrequency::Types& freqType,
                                   const std::string& stokesString) {
  LogIO os(LogOrigin("MSsimulator", "initSpWindows()", WHERE));

  Vector<int> stokesTypes(4);
  stokesTypes = Stokes::Undefined;
  std::string myStokesString = stokesString;
  int nCorr = 0;
  for (int j = 0; j < 4; j++) {
    while (myStokesString.substr(0, 1) == " ") {
      myStokesString.erase(0, 1);
    }

    if (myStokesString.length() == 0) break;

    stokesTypes(j) = Stokes::type(myStokesString.substr(0, 2));
    myStokesString.erase(0, 2);
    nCorr = j + 1;
    if (stokesTypes(j) == Stokes::Undefined) {
      os << " Undefined polarization type in input" << LogIO::POST;
    }
  }
  MSColumns msc(*ms_p);
  MSSpWindowColumns& spwc = msc.spectralWindow();
  MSDataDescColumns& ddc = msc.dataDescription();
  MSPolarizationColumns& polc = msc.polarization();
  int baseSpWID = spwc.nrow();
  os << "Creating new spectral window " << spWindowName << ", ID " << baseSpWID + 1 << LogIO::POST;
  // fill spectralWindow table
  ms_p->spectralWindow().addRow(1);
  ms_p->polarization().addRow(1);
  ms_p->dataDescription().addRow(1);
  spwc.numChan().put(baseSpWID, nChan);
  spwc.name().put(baseSpWID, spWindowName);
  spwc.netSideband().fillColumn(1);
  spwc.ifConvChain().fillColumn(0);
  spwc.freqGroup().fillColumn(0);
  spwc.freqGroupName().fillColumn("Group 1");
  spwc.flagRow().fillColumn(false);
  //  spwc.measFreqRef().fillColumn(MFrequency::TOPO);
  spwc.measFreqRef().fillColumn(freqType);
  polc.flagRow().fillColumn(false);
  ddc.flagRow().fillColumn(false);
  polc.numCorr().put(baseSpWID, nCorr);
  Vector<double> freqs(nChan), bandwidth(nChan);
  bandwidth = freqInc.getValue("Hz");
  ddc.spectralWindowId().put(baseSpWID, baseSpWID);
  ddc.polarizationId().put(baseSpWID, baseSpWID);
  double vStartFreq(startFreq.getValue("Hz"));
  double vFreqInc(freqInc.getValue("Hz"));
  for (int chan = 0; chan < nChan; chan++) {
    freqs(chan) = vStartFreq + chan * vFreqInc;
  }

  // translate stokesTypes into receptor products, catch invalid
  // fallibles.
  Matrix<int> corrProduct(static_cast<unsigned int>(2), static_cast<unsigned int>(nCorr));
  std::optional<int> fi;
  stokesTypes.resize(nCorr, true);
  for (int j = 0; j < nCorr; j++) {
    fi = Stokes::receptor1(Stokes::type(stokesTypes(j)));
    corrProduct(0, j) = (fi.has_value() ? *fi : 0);
    fi = Stokes::receptor2(Stokes::type(stokesTypes(j)));
    corrProduct(1, j) = (fi.has_value() ? *fi : 0);
  }
  spwc.refFrequency().put(baseSpWID, vStartFreq);
  spwc.chanFreq().put(baseSpWID, freqs);
  spwc.chanWidth().put(baseSpWID, bandwidth);
  spwc.effectiveBW().put(baseSpWID, bandwidth);
  spwc.resolution().put(baseSpWID, bandwidth);
  spwc.totalBandwidth().put(baseSpWID, nChan * vFreqInc);
  polc.corrType().put(baseSpWID, stokesTypes);
  polc.corrProduct().put(baseSpWID, corrProduct);

  {
    MSSpWindowColumns msSpW(ms_p->spectralWindow());
    int nSpw = ms_p->spectralWindow().nrow();
    if (nSpw == 0) nSpw = 1;
    Matrix<int> selection(2, nSpw);
    selection.row(0) = 0;  // start
    selection.row(1) = msSpW.numChan().getColumn();
    ArrayColumn<Complex> mcd(*ms_p, "MODEL_DATA");
    mcd.rwKeywordSet().define("CHANNEL_SELECTION", selection);
  }
}

// if known already e.g. from openfromms()
bool NewMSSimulator::getSpWindows(int& nSpw, Vector<std::string>& spWindowName, Vector<int>& nChan,
                                  Vector<Quantity>& startFreq, Vector<Quantity>& freqInc,
                                  Vector<std::string>& stokesString) {
  LogIO os(LogOrigin("MSsimulator", "getSpWindows()", WHERE));

  MSColumns msc(*ms_p);
  MSSpWindowColumns& spwc = msc.spectralWindow();
  // MSDataDescColumns& ddc=msc.dataDescription();
  MSPolarizationColumns& polc = msc.polarization();
  nSpw = spwc.nrow();

  spWindowName.resize(nSpw);
  nChan.resize(nSpw);
  startFreq.resize(nSpw);
  freqInc.resize(nSpw);
  stokesString.resize(nSpw);

  int nPols(polc.nrow());
  Vector<int> stokes(4);
  for (int i = 0; i < nSpw; i++) {
    spwc.name().get(i, spWindowName[i]);
    spwc.numChan().get(i, nChan[i]);
    double vStartFreq, vBW;  // vFreqInc
    spwc.refFrequency().get(i, vStartFreq);
    startFreq[i].setValue(vStartFreq);
    startFreq[i].setUnit("Hz");
    spwc.totalBandwidth().get(i, vBW);
    // yeah, ok - maybe they're not uniform.  we're doing what we can here.x
    freqInc[i].setValue(vBW / nChan[i]);
    freqInc[i].setUnit("Hz");
    // need to translate enum Stokes::type back into strings... there's no
    // easy way to do that in C++, but there is a Stokes Name function:
    int nCorr;
    if (nPols == nSpw) {
      polc.numCorr().get(i, nCorr);
      stokes.resize(nCorr);
      polc.corrType().get(i, stokes);
    } else if (nPols <= 0) {
      throw(AipsError("Polarations not defined in MSSimulator::getSpWindows"));
    } else {
      // if not specified for all spw, use the first one for all spw.
      polc.numCorr().get(0, nCorr);
      stokes.resize(nCorr);
      polc.corrType().get(0, stokes);
    }
    std::string t;
    for (int j = 0; j < nCorr; j++) t += Stokes::name(Stokes::StokesTypes(stokes(j))) + " ";
    stokesString[i] = t;
  }
  return true;
}

void NewMSSimulator::initFeeds(const std::string& mode) {
  LogIO os(LogOrigin("MSsimulator", "initFeeds()", WHERE));
  if (mode == "list") {
    os << "Mode list not supported without x,y,pol set" << LogIO::EXCEPTION;
  }

  Vector<double> x;
  Vector<double> y;
  Vector<std::string> pol;
  initFeeds(mode, x, y, pol);
}

// NOTE:  initAnt and initSpWindows must be called before this one!
void NewMSSimulator::initFeeds(const std::string& mode, const Vector<double>& x,
                               const Vector<double>& y, const Vector<std::string>& pol) {
  LogIO os(LogOrigin("MSsimulator", "initFeeds()", WHERE));

  MSColumns msc(*ms_p);
  MSAntennaColumns& antc = msc.antenna();
  int nAnt = antc.nrow();

  if (nAnt <= 0) {
    os << LogIO::SEVERE << "NewMSSimulator::initFeeds: must call initAnt() first" << LogIO::POST;
  }

  int nFeed = x.nelements();

  //  cout << "nFeed = " << nFeed << std::endl;

  std::string feedPol0 = "R", feedPol1 = "L";
  bool isList = false;
  if (nFeed > 1) {
    isList = true;
    if (x.nelements() != y.nelements()) {
      os << "Feed x and y must be the same length" << LogIO::EXCEPTION;
    }
    if (pol.nelements() != x.nelements()) {
      os << "Feed polarization list must be same length as the number of positions"
         << LogIO::EXCEPTION;
    }
    os << "Constructing FEED table from list" << LogIO::POST;
  } else {
    nFeed = 1;
    // mode == "perfect R L" OR "perfect X Y"
    if (mode.find("X") != std::string::npos) {
      feedPol0 = "X";
      feedPol1 = "Y";
    }
  }

  // cout << "Mode in initFeeds = " << mode << std::endl;
  // cout << "feedPol0,1 = " << feedPol0 << " " << feedPol1 << std::endl;

  int nRow = nFeed * nAnt;
  Vector<int> feedAntId(nRow);
  Vector<int> feedId(nRow);
  Vector<int> feedSpWId(nRow);
  Vector<int> feedBeamId(nRow);

  Vector<int> feedNumRec(nRow);
  Cube<double> beamOffset(2, 2, nRow);

  Matrix<std::string> feedPol(2, nRow);
  Matrix<double> feedXYZ(3, nRow);
  Matrix<double> feedAngle(2, nRow);
  Cube<Complex> polResp(2, 2, nRow);

  rownr_t iRow = 0;
  if (isList) {
    polResp = Complex(0.0, 0.0);
    for (int i = 0; i < nAnt; i++) {
      for (int j = 0; j < nFeed; j++) {
        feedAntId(iRow) = i;
        feedId(iRow) = j;
        feedSpWId(iRow) = -1;
        feedBeamId(iRow) = -1;
        feedNumRec(iRow) = 2;
        beamOffset(0, 0, iRow) = x(j);
        beamOffset(1, 0, iRow) = y(j);
        beamOffset(0, 1, iRow) = x(j);
        beamOffset(1, 1, iRow) = y(j);
        feedXYZ(0, iRow) = 0.0;
        feedXYZ(1, iRow) = 0.0;
        feedXYZ(2, iRow) = 0.0;
        feedAngle(0, iRow) = 0.0;
        feedAngle(1, iRow) = 0.0;
        if (pol(j).find("X") != std::string::npos) {
          feedPol(0, iRow) = "X";
          feedPol(1, iRow) = "Y";
        } else {
          feedPol(0, iRow) = "L";
          feedPol(1, iRow) = "R";
        }
        polResp(0, 0, iRow) = polResp(1, 1, iRow) = Complex(1.0, 0.0);
        os << "Row " << iRow + 1 << " : Feed " << j + 1 << " on antenna " << i + 1 << " " << x(j)
           << " " << y(j) << " " << pol(j) << LogIO::POST;
        iRow++;
      }
    }
  } else {
    polResp = Complex(0.0, 0.0);
    for (int i = 0; i < nAnt; i++) {
      feedAntId(iRow) = i;
      feedId(iRow) = 0;
      feedSpWId(iRow) = -1;
      feedBeamId(iRow) = -1;
      feedNumRec(iRow) = 2;
      beamOffset(0, 0, iRow) = 0.0;
      beamOffset(1, 0, iRow) = 0.0;
      beamOffset(0, 1, iRow) = 0.0;
      beamOffset(1, 1, iRow) = 0.0;
      feedXYZ(0, iRow) = 0.0;
      feedXYZ(1, iRow) = 0.0;
      feedXYZ(2, iRow) = 0.0;
      feedAngle(0, iRow) = 0.0;
      feedAngle(1, iRow) = 0.0;
      feedPol(0, iRow) = feedPol0;
      feedPol(1, iRow) = feedPol1;
      polResp(0, 0, iRow) = polResp(1, 1, iRow) = Complex(1.0, 0.0);
      iRow++;
    }
  }

  // fill Feed table - don't check to see if any of the positions match
  MSFeedColumns& feedc = msc.feed();
  int numFeeds = feedc.nrow();
  Slicer feedSlice(IPosition(1, numFeeds), IPosition(1, nRow + numFeeds - 1), IPosition(1, 1),
                   Slicer::endIsLast);
  ms_p->feed().addRow(nRow);
  feedc.antennaId().putColumnRange(feedSlice, feedAntId);
  feedc.feedId().putColumnRange(feedSlice, feedId);
  feedc.spectralWindowId().putColumnRange(feedSlice, feedSpWId);
  feedc.beamId().putColumnRange(feedSlice, feedBeamId);
  feedc.numReceptors().putColumnRange(feedSlice, feedNumRec);
  feedc.position().putColumnRange(feedSlice, feedXYZ);
  const double forever = 1.e30;
  for (int i = numFeeds; i < (nRow + numFeeds); i++) {
    feedc.beamOffset().put(i, beamOffset.xyPlane(i - numFeeds));
    feedc.polarizationType().put(i, feedPol.column(i - numFeeds));
    feedc.polResponse().put(i, polResp.xyPlane(i - numFeeds));
    feedc.receptorAngle().put(i, feedAngle.column(i - numFeeds));
    feedc.time().put(i, 0.0);
    feedc.interval().put(i, forever);
  }
  os << "Added rows to FEED table" << LogIO::POST;
}

bool NewMSSimulator::getFeedMode(std::string& mode) {
  LogIO os(LogOrigin("MSsimulator", "getFeedMode()", WHERE));

  MSColumns msc(*ms_p);
  MSAntennaColumns& antc = msc.antenna();
  int nAnt = antc.nrow();

  if (nAnt <= 0) {
    os << LogIO::SEVERE << "NewMSSimulator::getFeeds: must call initAnt() first" << LogIO::POST;
  }

  MSFeedColumns& feedc = msc.feed();
  int numFeeds = feedc.nrow();

  if (numFeeds > nAnt)
    mode = "list";
  else {
    if (numFeeds < 1) return false;
    // quick and dirty - assume all ants the same kind
    Vector<std::string> feedPol(2);
    feedc.polarizationType().get(0, feedPol, true);
    // we only support setting perfect feeds in Simulator.
    int nF = feedPol.shape()[0];
    if (nF < 2)
      mode = feedPol[0];
    else
      mode = feedPol[0] + " " + feedPol[1];
  }
  return true;
}

NewMSSimulator::~NewMSSimulator() {}

NewMSSimulator& NewMSSimulator::operator=(const NewMSSimulator& other) {
  if (this == &other) return *this;
  // copy state...
  return *this;
}

void NewMSSimulator::settimes(const Quantity& qIntegrationTime, const bool useHourAngle,
                              const MEpoch& mRefTime)

{
  LogIO os(LogOrigin("NewMSSimulator", "settimes()", WHERE));

  qIntegrationTime_p = qIntegrationTime;
  useHourAngle_p = useHourAngle;
  mRefTime_p = mRefTime;
  if (useHourAngle_p) {
    hourAngleDefined_p = false;
  }
  t_offset_p = 0.0;
}

// old interface:
void NewMSSimulator::observe(const std::string& sourceName, const std::string& spWindowName,
                             const Quantity& qStartTime, const Quantity& qStopTime,
                             const bool add_observation, const bool state_sig, const bool state_ref,
                             const double& state_cal, const double& state_load,
                             const unsigned int state_sub_scan, const std::string& state_obs_mode,
                             const std::string& observername, const std::string& projectname) {
  Vector<std::string> sourceNames(1, sourceName);
  Vector<Quantity> qStartTimes(1, qStartTime);
  Vector<Quantity> qStopTimes(1, qStopTime);
  Vector<MDirection> directions;  // constructs Array<T>(IPosition(1,0))

  NewMSSimulator::observe(sourceNames, spWindowName, qStartTimes, qStopTimes, directions,
                          add_observation, state_sig, state_ref, state_cal, state_load,
                          state_sub_scan, state_obs_mode, observername, projectname);
}

// new interface:
void NewMSSimulator::observe(const Vector<std::string>& sourceNames,
                             const std::string& spWindowName, const Vector<Quantity>& qStartTimes,
                             const Vector<Quantity>& qStopTimes,
                             const Vector<MDirection>& directions, const bool add_observation,
                             const bool state_sig, const bool state_ref, const double& state_cal,
                             const double& state_load, const unsigned int state_sub_scan,
                             const std::string& state_obs_mode, const std::string& observername,
                             const std::string& projectname) {
  // It is assumed that if there are multiple pointings, that they
  // are in chronological order.  There is not (yet) any checking that
  // e.g. startTimes[2] not be less than stopTimes[1]

  // LogIO os(LogOrigin("NewMSSimulator", "observe()", WHERE));
  LogIO os(LogOrigin("NewMSSimulator", "observe()"));

  MSColumns msc(*ms_p);

  // Do we have antenna information?
  MSAntennaColumns& antc = msc.antenna();
  if (antc.nrow() == 0) {
    os << "Antenna information not yet defined" << LogIO::EXCEPTION;
  }
  int nAnt = antc.nrow();
  Vector<double> antDiam;
  antc.dishDiameter().getColumn(antDiam);
  Matrix<double> antXYZ(3, nAnt);
  antc.position().getColumn(antXYZ);

  MSDerivedValues msd;
  msd.setAntennas(msc.antenna());

  // Do we have feed information?
  MSFeedColumns& feedc = msc.feed();
  if (feedc.nrow() == 0) {
    os << "Feed information not yet defined" << LogIO::EXCEPTION;
  }
  int nFeed = feedc.nrow() / nAnt;

  // Spectral window
  MSSpWindowColumns& spwc = msc.spectralWindow();
  if (spwc.nrow() == 0) {
    os << "Spectral window information not yet defined" << LogIO::EXCEPTION;
  }
  int baseSpWID = spwc.nrow();
  int existingSpWID = -1;
  // Check for existing spectral window with correct name
  if (baseSpWID > 0) {
    Vector<std::string> spWindowNames;
    spwc.name().getColumn(spWindowNames);
    for (unsigned int i = 0; i < spWindowNames.nelements(); i++) {
      if (spWindowNames(i) == spWindowName) {
        existingSpWID = i;
        break;
      }
    }
  }
  if (existingSpWID < 0) {
    os << "Spectral window named " << spWindowName << " not yet defined" << LogIO::EXCEPTION;
  }
  MSPolarizationColumns& polc = msc.polarization();
  baseSpWID = existingSpWID;
  double startFreq;
  Vector<double> resolution;
  spwc.refFrequency().get(baseSpWID, startFreq);
  spwc.resolution().get(baseSpWID, resolution);
  int nChan = resolution.nelements();
  Matrix<int> corrProduct;
  polc.corrProduct().get(baseSpWID, corrProduct);
  int nCorr = corrProduct.ncolumn();
  //  {
  //    std::ostringstream oss;
  //    oss << "Spectral window : "<<spWindowName<<std::endl
  //	<< "     reference frequency : " << startFreq/1.0e9 << "GHz" << std::endl
  //	<< "     number of channels : " << nChan << std::endl
  //	<< "     total bandwidth : " << nChan*freqInc/1.0e9 << "GHz" << std::endl
  //	<< "     number of correlations : " << nCorr << std::endl;
  //    os<<String(oss)<<LogIO::DEBUG1;
  //  }

  // (first) Field
  // if directions[0]==0 then we need to get the direction from the fieldName

  MSFieldColumns& fieldc = msc.field();
  if (fieldc.nrow() == 0) {
    os << "Field information not yet defined" << LogIO::EXCEPTION;
  }
  int baseFieldID = fieldc.nrow();
  int existingFieldID = -1;
  int iSrc = 0;

  // Check for existing field with correct name
  if (baseFieldID > 0) {
    Vector<std::string> fieldNames;
    fieldc.name().getColumn(fieldNames);
    for (unsigned int i = 0; i < fieldNames.nelements(); i++) {
      if (fieldNames(i) == sourceNames[iSrc]) {
        existingFieldID = i;
        break;
      }
    }
  }

  if (existingFieldID < 0) {
    os << "Field named " << sourceNames[iSrc] << " not yet defined" << LogIO::EXCEPTION;
  }
  Vector<MDirection> fcs(1);
  fieldc.phaseDirMeasCol().get(existingFieldID, fcs);
  msd.setFieldCenter(fcs(0));
  MDirection fieldCenter = fcs(0);
  {
    os << "First source: " << sourceNames[iSrc] << " @ " << formatDirection(fieldCenter)
       << std::endl;
  }

  // A bit ugly solution to extract the information about beam offsets
  Cube<RigidVector<double, 2>> beam_offsets;
  Vector<std::string> antenna_mounts;
  {  // to close MSIter, when the job is done
    MSFeedParameterExtractor msfpe_tmp(*ms_p);
    beam_offsets = msfpe_tmp.getBeamOffsets();
    antenna_mounts = msfpe_tmp.antennaMounts();
  }
  if (beam_offsets.nplane() != (unsigned int)nFeed || beam_offsets.ncolumn() != (unsigned int)nAnt)
    os << "Feed table format is incompatible with existing code of NewMSSimulator::observe"
       << LogIO::EXCEPTION;
  //

  // Now we know where we are and where we are pointing,
  // we can do the time calculations

  // Note: we'll set Tend here to the end of potentially multiple pointings,
  // but we're using the t_offset_p calculated for only the _first_ pointing
  // which could lead to subtle effects

  double Tstart, Tend, Tint;
  // number of pointings:
  int nPts = qStartTimes.shape()(0);
  AlwaysAssert(nPts == qStopTimes.shape()(0), AipsError);
  AlwaysAssert(nPts == sourceNames.shape()(0), AipsError);

  Tint = qIntegrationTime_p.getValue("s");

  MEpoch::Ref tref(MEpoch::TAI);
  MEpoch::Convert tconvert(mRefTime_p, tref);
  MEpoch taiRefTime = tconvert();

  // until the qStartTime represents the starting Hour Angle
  if (useHourAngle_p && !hourAngleDefined_p) {
    msd.setEpoch(mRefTime_p);
    msd.setFieldCenter(fieldCenter);                               // set to first sourceName above
    t_offset_p = -msd.hourAngle() * 3600.0 * 180.0 / M_PI / 15.0;  // in seconds
    hourAngleDefined_p = true;
    //      os << "Times specified are interpreted as hour angles for first source observed" <<
    //      std::endl
    //	 << "     offset in time = " << t_offset_p / 3600.0 << " hours from "
    //	 << formatTime(taiRefTime.get("s").getValue("s")) << LogIO::DEBUG1;
  }

  Tstart = qStartTimes(0).getValue("s") + taiRefTime.get("s").getValue("s") + t_offset_p;
  Tend = qStopTimes(nPts - 1).getValue("s") + taiRefTime.get("s").getValue("s") + t_offset_p;
  os << "Full time range: " << formatTime(Tstart) << " -- " << formatTime(Tend)
     << " TAI with int = " << Tint << LogIO::POST;

  // fill Observation Table if desired. Eventually we should fill
  // in the schedule information
  MSObservation& obs = ms_p->observation();
  MSObservationColumns& obsc = msc.observation();
  int nobsrow = obsc.nrow();
  int64_t row = ms_p->nrow() - 1;
  int maxObsId = -1;
  int maxArrayId = 0;

  // cout << "OBSERVATION table has "<< nobsrow << " rows"<<std::endl;

  if (add_observation or nobsrow <= 0) {
    obs.addRow();
    obsc.telescopeName().put(nobsrow, telescope_p);
    Vector<double> timeRange(2);
    timeRange(0) = Tstart;
    timeRange(1) = Tend;
    obsc.timeRange().put(nobsrow, timeRange);
    obsc.observer().put(nobsrow, observername);
    obsc.project().put(nobsrow, projectname);

    nobsrow = obsc.nrow();
    Vector<int> tmpids(row + 1);
    tmpids = msc.observationId().getColumn();
    if (tmpids.nelements() > 0) maxObsId = max(tmpids);
    tmpids = msc.arrayId().getColumn();
    if (tmpids.nelements() > 0) maxArrayId = max(tmpids);

    // cout << "OBSERVATION table added to; nobsrow now ="<< nobsrow <<std::endl;
  }

  // fill STATE column, only adding a new row if uniquely new params have been
  // given; from int ASDM2MSFiller::addUniqueState(

  MSState& msstate = ms_p->state();
  MSStateColumns& msstateCol = msc.state();
  int staterow = -1;  // the state row to use in the main table

  // cout << "STATE table has " <<msstate.nrow() <<"rows.. searching for match"<<std::endl;

  for (unsigned int i = 0; i < msstate.nrow(); i++) {
    if ((msstateCol.sig()(i) == state_sig) && (msstateCol.ref()(i) == state_ref) &&
        (msstateCol.cal()(i) == state_cal) && (msstateCol.load()(i) == state_load) &&
        (msstateCol.subScan()(i) == (int)state_sub_scan) &&
        (msstateCol.obsMode()(i).compare(state_obs_mode) == 0)) {
      staterow = i;
    }
  }

  // cout << " (matching) staterow = "<<staterow<< std::endl;

  if (staterow < 0) {
    msstate.addRow();
    staterow = msstate.nrow() - 1;
    msstateCol.sig().put(staterow, state_sig);
    msstateCol.ref().put(staterow, state_ref);
    msstateCol.cal().put(staterow, state_cal);
    msstateCol.load().put(staterow, state_load);
    msstateCol.subScan().put(staterow, state_sub_scan);
    msstateCol.obsMode().put(staterow, std::string(state_obs_mode));
    msstateCol.flagRow().put(staterow, false);
  }

  // cout << " after adding a row, staterow = "<<staterow<< std::endl;

  // RI TODO make sure to actually set correct state row in ms cols

  double Time = Tstart;
  bool firstTime = true;

  // Start scan number from last one (if there was one)
  int64_t nMSRows = ms_p->nrow();

  // init counters past end
  int scan = 0;

  if (nMSRows > 0) {
    msc.scanNumber().get(nMSRows - 1, scan);
  }

  // We can extend the ms and the hypercubes just once
  int nBaselines;
  if (autoCorrelationWt_p > 0.0) {
    nBaselines = nAnt * (nAnt + 1) / 2;
  } else {
    nBaselines = nAnt * (nAnt - 1) / 2;
  }
  int64_t nNewRows = nBaselines * nFeed;

  // Int nIntegrations=max(1, Int(0.5+(Tend-Tstart)/Tint));
  int nIntegrations = 0;
  double Tstarti, Tendi;
  for (int i = 0; i < nPts; i++) {
    Tstarti = qStartTimes(i).getValue("s");
    // don't need to add RefTime and offset since we're just using the diff in this loop:
    Tendi = qStopTimes(i).getValue("s");
    nIntegrations += max(1, int(0.5 + (Tendi - Tstarti) / Tint));
  }

  nNewRows *= nIntegrations;

  // We need to do addition in this order to get a new TSM file.

  // Various conditions for new hypercube
  bool needNewHyperCube = false;
  if (hasHyperCubes_p) {
    if (hyperCubeID_p < 0) needNewHyperCube = true;
    if (lastSpWID_p < 0) {
      needNewHyperCube = true;
    } else if ((baseSpWID != lastSpWID_p) && (lastNchan_p != nChan)) {
      needNewHyperCube = true;
    }
    if ((maxData_p > 0) && (dataWritten_p > maxData_p)) {
      needNewHyperCube = true;
    }
  }
  if (needNewHyperCube) {
    hyperCubeID_p++;
    //    os << "Creating new hypercube " << hyperCubeID_p+1 << LogIO::DEBUG1;
    addHyperCubes(hyperCubeID_p, nBaselines, nChan, nCorr);
    dataWritten_p = 0;
    lastSpWID_p = baseSpWID;
    lastNchan_p = nChan;
  }
  // ... Next extend the table
  //  os << "Adding " << nNewRows << " rows" << LogIO::DEBUG1;
  ms_p->addRow(nNewRows);

  // ... Finally extend the hypercubes
  if (hasHyperCubes_p) {
    Record tileId;
    tileId.define(sigmaTileId, static_cast<int>(10 * hyperCubeID_p));
    sigmaAcc_p.extendHypercube(nNewRows, tileId);
    tileId.define(dataTileId, static_cast<int>(10 * hyperCubeID_p + 1));
    dataAcc_p.extendHypercube(nNewRows, tileId);
    tileId.define(scratchDataTileId, static_cast<int>(10 * hyperCubeID_p + 2));
    scratchDataAcc_p.extendHypercube(nNewRows, tileId);
    tileId.define(flagTileId, static_cast<int>(10 * hyperCubeID_p + 3));
    flagAcc_p.extendHypercube(nNewRows, tileId);
    // Size of scratch columns
    double thisChunk = 16.0 * double(nChan) * double(nCorr) * double(nNewRows);
    dataWritten_p += thisChunk;
    //    os << "Written " << thisChunk/(1024.0*1024.0) << " Mbytes to scratch columns" <<
    //    LogIO::DEBUG1;
  }

  Matrix<Complex> data(nCorr, nChan);
  data.set(Complex(0.0));

  Matrix<bool> flag(nCorr, nChan);
  flag = false;

  os << "Calculating a total of " << nIntegrations << " integrations" << std::endl << LogIO::POST;

  for (int feed = 0; feed < nFeed; feed++) {
    // if (nFeed)
    //        os << "Processing feed "<<feed<< LogIO::DEBUG1;
    // for now assume that all feeds have the same offsets w.r.t.
    // antenna frame for all antennas
    RigidVector<double, 2> beamOffset = beam_offsets(0, 0, feed);

    for (int pointing = 0; pointing < nPts; pointing++) {
      Tstart = qStartTimes(pointing).getValue("s") + taiRefTime.get("s").getValue("s") + t_offset_p;
      Tend = qStopTimes(pointing).getValue("s") + taiRefTime.get("s").getValue("s") + t_offset_p;
      nIntegrations = max(1, int(0.5 + (Tend - Tstart) / Tint));
      Time = Tstart;

      // current phase center for a beam without offset
      // For each individual beam pointing center always coincides
      // with the phase center

      // Note from a previous developer:
      // ???? May be we can use fcs defined earlier instead of fc ????
      // RI 201001 I think that's true unless it gets screwed up when
      // feed_phc is flipped below, or by the setFieldCenter call

      // MDirection fc = msc.field().phaseDirMeas(baseFieldID);

      // sadly, the default direction is the north pole - if we observe
      // there we're going to have problems....
      MDirection northPole;

      // One call to observe corresponds to at least one scan, depending on whether sourceName has
      // different values or not.
      if (pointing == 0) {
        scan++;
      } else {
        if (not(sourceNames(pointing) == sourceNames(pointing - 1))) {
          scan++;

          // Check for existing field with correct name
          existingFieldID = -1;
          if (baseFieldID > 0) {
            Vector<std::string> fieldNames;
            fieldc.name().getColumn(fieldNames);
            for (unsigned int i = 0; i < fieldNames.nelements(); i++) {
              if (fieldNames(i) == sourceNames(pointing)) {
                existingFieldID = i;
                break;
              }
            }
          }

          if (existingFieldID < 0) {
            os << "   Field " << pointing << ": " << sourceNames(pointing) << " not yet defined"
               << LogIO::EXCEPTION;
          }
          fcs = northPole;
          fieldc.phaseDirMeasCol().get(existingFieldID, fcs);
          // msd.setFieldCenter(fcs(0)); // do this below
          // fieldCenter=fcs(0);
        }
      }

      // RI 201001
      // if direction is nonzero use that instead of baseFieldID direction
      // RI TODO there doesn't seem to be a way to compare two measures
      // i'll compare the angles for now but if the frames are different...
      if (directions.shape()(0) > 0) {
        if (not(directions(pointing).getAngle() == northPole.getAngle())) {
          fcs = directions(pointing);
        }
      }
      msd.setFieldCenter(fcs(0));
      fieldCenter = fcs(0);

      if (pointing < 20) {
        os << LogIO::DEBUG1 << "   Field " << pointing << ": " << sourceNames(pointing) << " @ "
           << formatDirection(fieldCenter) << " for " << nIntegrations << " integrations "
           << std::endl;
      } else {
        if (pointing == 20) {
          os << LogIO::DEBUG1 << "   (continuing without printing to log -- see MS for details) "
             << std::endl
             << LogIO::POST;
        }
      }

      for (int integration = 0; integration < nIntegrations; integration++) {
        MEpoch epUT1(Quantity(Time / C::day, "d"), MEpoch::UT1);
        MEpoch::Ref refGMST1(MEpoch::GMST1);
        MEpoch::Convert epGMST1(epUT1, refGMST1);
        double gmst = epGMST1().get("d").getValue("d");
        gmst = (gmst - int(gmst)) * (2.0 * M_PI);  // Into Radians

        MEpoch ep(Quantity((Time + Tint / 2), "s"), MEpoch::UT1);
        msd.setEpoch(ep);

        msd.setAntenna(0);  // assume for now that all par. angles are the same

        Vector<bool> isShadowed(nAnt);
        isShadowed.set(false);
        Vector<bool> isTooLow(nAnt);
        isTooLow.set(false);
        double fractionBlocked1 = 0.0, fractionBlocked2 = 0.0;
        int64_t startingRow = row;
        double diamMax2 = square(max(antDiam));

        // fringe stopping center could be different for different feeds
        MDirection feed_phc = fcs(0);

        // Do the first row outside the loop
        msc.scanNumber().put(row + 1, scan);
        msc.fieldId().put(row + 1, existingFieldID);
        msc.dataDescId().put(row + 1, baseSpWID);
        msc.time().put(row + 1, Time + Tint / 2);
        msc.timeCentroid().put(row + 1, Time + Tint / 2);
        msc.arrayId().put(row + 1, maxArrayId);
        msc.processorId().put(row + 1, 0);
        msc.exposure().put(row + 1, Tint);
        msc.interval().put(row + 1, Tint);
        msc.observationId().put(row + 1, maxObsId + 1);
        msc.stateId().put(row + 1, staterow);

        // assume also that all mounts are the same and posit. angle is the same
        if (antenna_mounts[0] == "ALT-AZ" || antenna_mounts[0] == "alt-az") {
          // parallactic angle rotation is necessary
          SquareMatrix<double, 2> xform(SquareMatrix<double, 2>::General);
          // SquareMatrix' default constructor is a bit strange, we probably
          // need to change it in the future

          const double pa = msd.parAngle();
          const double cpa = cos(pa);
          const double spa = sin(pa);
          xform(0, 0) = cpa;
          xform(1, 1) = cpa;
          xform(0, 1) = -spa;
          xform(1, 0) = spa;
          beamOffset *= xform;
        }
        // x direction is flipped to convert az-el type frame to ra-dec
        feed_phc.shift(-beamOffset(0), beamOffset(1), true);
        /// Below code is replaced with calcUVW that does a baseline conversion
        /// to J2000 too

        //      Double ra, dec; // current phase center
        //      ra = feed_phc.getAngle().getValue()(0);
        //      dec = feed_phc.getAngle().getValue()(1);

        // Transformation from antenna position difference (ant2-ant1) to uvw
        //      Double H0 = gmst-ra, sH0=sin(H0), cH0=cos(H0), sd=sin(dec), cd=cos(dec);
        //      Matrix<Double> trans(3,3,0);
        //      trans(0,0) = -sH0;    trans(0,1) = -cH0;
        //      trans(1,0) =  sd*cH0; trans(1,1) = -sd*sH0; trans(1,2) = -cd;
        //      trans(2,0) = -cd*cH0; trans(2,1) = cd*sH0;  trans(2,2) = -sd;
        //      Matrix<Double> antUVW(3,nAnt);

        // for (Int ant1=0; ant1<nAnt; ant1++)
        //           antUVW.column(ant1)=product(trans,antXYZ.column(ant1));
        // Rotate antennas to correct frame
        Matrix<double> antUVW(3, nAnt);
        calcAntUVW(ep, feed_phc, antUVW);

        for (int ant1 = 0; ant1 < nAnt; ant1++) {
          double x1 = antUVW(0, ant1), y1 = antUVW(1, ant1), z1 = antUVW(2, ant1);
          int startAnt2 = ant1 + 1;
          if (autoCorrelationWt_p > 0.0) startAnt2 = ant1;
          for (int ant2 = startAnt2; ant2 < nAnt; ant2++) {
            row++;

            msc.antenna1().put(row, ant1);
            msc.antenna2().put(row, ant2);
            msc.feed1().put(row, feed);
            msc.feed2().put(row, feed);

            double x2 = antUVW(0, ant2), y2 = antUVW(1, ant2), z2 = antUVW(2, ant2);
            Vector<double> uvwvec(3);
            uvwvec(0) = x2 - x1;
            uvwvec(1) = y2 - y1;
            uvwvec(2) = z2 - z1;
            msc.uvw().put(row, uvwvec);

            data.set(Complex(0., 0.));
            msc.data().put(row, data);
            msc.data().put(row, data);
            msc.flag().put(row, flag);
            msc.flagRow().put(row, false);

            msc.correctedData().setShape(row, data.shape());
            msc.correctedData().put(row, data);
            msc.modelData().setShape(row, data.shape());
            msc.modelData().put(row, data);

            if (ant1 != ant2) {
              blockage(fractionBlocked1, fractionBlocked2, uvwvec, antDiam(ant1), antDiam(ant2));
              if (fractionBlocked1 > fractionBlockageLimit_p) {
                isShadowed(ant1) = true;
              }
              if (fractionBlocked2 > fractionBlockageLimit_p) {
                isShadowed(ant2) = true;
              }
            }

            // Deal with differing diameter case
            float sigma1 = diamMax2 / (antDiam(ant1) * antDiam(ant2));
            float wt = 1 / square(sigma1);
            if (ant1 == ant2) {
              wt *= autoCorrelationWt_p;
            }
            Vector<float> tmp(nCorr);
            tmp = wt;
            msc.weight().put(row, tmp);
            tmp = sigma1;
            msc.sigma().put(row, tmp);
          }
        }

        // go back and flag weights based on shadowing
        // Future option: we could increase sigma based on
        // fraction shadowed.
        Matrix<bool> trueFlag(nCorr, nChan);
        trueFlag = true;

        int64_t reRow = startingRow;
        for (int ant1 = 0; ant1 < nAnt; ant1++) {
          int startAnt2 = ant1 + 1;
          if (autoCorrelationWt_p > 0.0) startAnt2 = ant1;
          for (int ant2 = startAnt2; ant2 < nAnt; ant2++) {
            reRow++;
            if (isShadowed(ant1) || isShadowed(ant2)) {
              msc.flag().put(reRow, trueFlag);
              msc.flagRow().put(reRow, true);
            }
          }
        }

        // Find antennas pointing below the elevation limit
        Vector<double> azel(2);
        for (int ant1 = 0; ant1 < nAnt; ant1++) {
          // We want to find elevation for each antenna separately (for VLBI)
          msd.setAntenna(ant1);
          azel = msd.azel().getAngle("rad").getValue("rad");

          if (azel(1) < elevationLimit_p.getValue("rad")) {
            isTooLow(ant1) = true;
          }
          if (firstTime) {
            firstTime = false;
            //	  Double ha1 = msd.hourAngle() *  180.0/C::pi / 15.0;
            //	  os << "Starting conditions for antenna 1: " << LogIO::DEBUG1;
            //	  os << "     time = " << formatTime(Time) << LogIO::DEBUG1;
            //	  os << "     scan = " << scan+1 << LogIO::DEBUG1;
            //	  os << "     az   = " << azel(0) *  180.0/C::pi << " deg" << LogIO::DEBUG1;
            //	  os << "     el   = " << azel(1) *  180.0/C::pi<< " deg" << LogIO::DEBUG1;
            //	  os << "     ha   = " << ha1 << " hours" << LogIO::DEBUG1;
          }
        }

        // Now flag all antennas pointing below the elevation limit
        reRow = startingRow;
        for (int ant1 = 0; ant1 < nAnt; ant1++) {
          int startAnt2 = ant1 + 1;
          if (autoCorrelationWt_p > 0.0) startAnt2 = ant1;
          for (int ant2 = startAnt2; ant2 < nAnt; ant2++) {
            reRow++;
            if (isTooLow(ant1) || isTooLow(ant2)) {
              msc.flag().put(reRow, trueFlag);
              msc.flagRow().put(reRow, true);
            }
          }
        }

        // this is all still inside the single integration loop
        int64_t numpointrows = nAnt;
        MSPointingColumns& pointingc = msc.pointing();
        int numPointing = pointingc.nrow();
        ms_p->pointing().addRow(numpointrows);
        numpointrows += numPointing;
        double Tint = qIntegrationTime_p.getValue("s");
        Vector<MDirection> direction(1);
        direction(0) = fieldCenter;
        for (int m = numPointing; m < (numPointing + nAnt); m++) {
          pointingc.numPoly().put(m, 0);
          pointingc.interval().put(m, -1);
          pointingc.tracking().put(m, true);
          /// pointingc.time().put(m,Time);
          pointingc.time().put(m, Time + Tint / 2);
          pointingc.timeOrigin().put(m, Tstart);
          pointingc.interval().put(m, Tint);
          pointingc.antennaId().put(m, m - numPointing);
          pointingc.directionMeasCol().put(m, direction);
          pointingc.targetMeasCol().put(m, direction);
        }
        Time += Tint;  // also reset at the start of each pointing
      }  // time ranges
    }  // feeds
  }  // pointings

  {
    msd.setAntenna(0);
    Vector<double> azel = msd.azel().getAngle("rad").getValue("rad");

    // sadly, messages from Core don't get filtered very well by casapy.
    //    Double ha1 = msd.hourAngle() *  180.0/C::pi / 15.0;
    //    os << "Stopping conditions for antenna 1: " << LogIO::DEBUG1;
    //    os << "     time = " << formatTime(Time) << LogIO::DEBUG1;
    //    os << "     scan = " << scan+1 << LogIO::DEBUG1;
    //    os << "     az   = " << azel(0) *  180.0/C::pi << " deg" << LogIO::DEBUG1;
    //    os << "     el   = " << azel(1) *  180.0/C::pi << " deg" << LogIO::DEBUG1;
    //    os << "     ha   = " << ha1 << " hours" << LogIO::DEBUG1;
  }

  //  os << (row+1) << " visibilities simulated " << LogIO::DEBUG1;
  //  os << nShadowed << " visibilities flagged due to shadowing " << LogIO::DEBUG1;
  //  os << nSubElevation << " visibilities flagged due to elevation limit of " <<
  //    elevationLimit_p.getValue("deg") << " degrees " << std::endl << LogIO::DEBUG1;
}

// Calculates the fractional blockage of one antenna by another
// We will want to put this somewhere else eventually, but I don't yet know where!
// Till then.
// Stolen from Fred Schwab
void NewMSSimulator::blockage(double& fraction1, double& fraction2, const Vector<double>& uvw,
                              const double diam1, const double diam2) {
  double separation = sqrt(square(uvw(0)) + square(uvw(1)));
  double rmin = 0.5 * min(abs(diam1), abs(diam2));
  double rmax = 0.5 * max(abs(diam1), abs(diam2));
  if (separation >= (rmin + rmax)) {
    fraction1 = 0.0;
    fraction2 = 0.0;
  } else if ((separation + rmin) <= rmax) {
    fraction1 = min(1.0, square(abs(diam2) / abs(diam1)));
    fraction2 = min(1.0, square(abs(diam1) / abs(diam2)));
  } else {
    double c = separation / (0.5 * abs(diam1));
    double s = abs(diam2) / abs(diam1);
    double sinb =
        sqrt(2.0 * (square(c * s) + square(c) + square(s)) - pow(c, 4.0) - pow(s, 4.0) - 1.0) /
        (2.0 * c);
    double sina = sinb / s;
    //  Due to roundoff, sina or sinb might be ever so slightly larger than 1
    //  in the case of unequal radii, with the center of one antenna pattern
    //  inside the other:
    sinb = min(1.0, sinb);
    sina = min(1.0, sina);

    double b = asin(sinb);
    double a = asin(sina);
    double area = (square(s) * a + b) - (square(s) * sina * cos(a) + sinb * cos(b));
    fraction1 = area / M_PI;
    fraction2 = fraction1 / square(s);
  }
  // if antenna1 is in behind, w is > 0, 2 is NOT shadowed
  if (uvw(2) > 0.0) fraction2 = 0.0;
  // if antenna1 is in front, w is < 0, 1 is NOT shadowed
  if (uvw(2) < 0.0) fraction1 = 0.0;

  return;
}

std::string NewMSSimulator::formatDirection(const MDirection& direction) {
  MVAngle mvRa = direction.getAngle().getValue()(0);
  MVAngle mvDec = direction.getAngle().getValue()(1);
  std::ostringstream oss;
  oss.setf(ios::left, ios::adjustfield);
  oss.width(14);
  oss << mvRa(0.0).string(MVAngle::TIME, 8);
  oss.width(14);
  oss << mvDec.string(MVAngle::DIG2, 8);
  oss << "     " << MDirection::showType(direction.getRef().getType());
  return oss.str();
}

std::string NewMSSimulator::formatTime(const double time) {
  MVTime mvtime(Quantity(time, "s"));
  return mvtime.string(MVTime::DMY, 7);
}

bool NewMSSimulator::calcAntUVW(MEpoch& epoch, MDirection& refdir, Matrix<double>& uvwAnt) {
  MSColumns msc(*ms_p);
  // Lets define a Measframe with the telescope nominal position
  MPosition obsPos;
  if (!MeasTable::Observatory(obsPos, telescope_p)) {
    // not a known observatory then lets use antenna(0) position...as ref pos
    // does not matter really as the difference will make the baseline
    obsPos = msc.antenna().positionMeas()(0);
  }

  MVPosition basePos = obsPos.getValue();
  MeasFrame measFrame(obsPos);
  measFrame.set(epoch);
  measFrame.set(refdir);
  MVBaseline mvbl;
  MBaseline basMeas;
  MBaseline::Ref basref(MBaseline::ITRF, measFrame);
  basMeas.set(mvbl, basref);
  basMeas.getRefPtr()->set(measFrame);
  // going to convert from ITRF vector to J2000 baseline vector I guess !
  if (refdir.getRef().getType() != MDirection::J2000)
    throw(AipsError("Ref direction is not in  J2000 "));

  int nAnt = msc.antenna().nrow();
  uvwAnt.resize(3, nAnt);
  MBaseline::Convert elconv(basMeas, MBaseline::Ref(MBaseline::J2000));
  Muvw::Convert uvwconv(Muvw(), Muvw::Ref(Muvw::J2000, measFrame));
  for (int k = 0; k < nAnt; ++k) {
    MPosition antpos = msc.antenna().positionMeas()(k);

    MVBaseline mvblA(obsPos.getValue(), antpos.getValue());
    basMeas.set(mvblA, basref);
    MBaseline bas2000 = elconv(basMeas);
    MVuvw uvw2000(bas2000.getValue(), refdir.getValue());
    const Vector<double>& xyz = uvw2000.getValue();
    uvwAnt.column(k) = xyz;
  }

  return true;
}

}  // namespace casacore
