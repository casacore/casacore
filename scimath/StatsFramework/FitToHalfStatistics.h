// # Copyright (C) 2000,2001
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
// #

#ifndef SCIMATH_FITTOHALFSTATISTICS_H
#define SCIMATH_FITTOHALFSTATISTICS_H

#include <casacore/casa/aips.h>

#include <casacore/scimath/StatsFramework/ConstrainedRangeStatistics.h>
#include <casacore/scimath/StatsFramework/FitToHalfStatisticsData.h>

namespace casacore {

// Class to calculate statistics using the so-called fit to half algorithm. In
// this algorithm, a center value is specified, and only points greater or equal
// or less or equal this value are included. Furthermore, each of the included
// points is reflected about the center value, and these virtual points are
// added to the included points and the union of sets of included real points
// and virtual points are used for computing statistics. The specified center
// point is therefore the mean and median of the resulting distribution, and the
// total number of points is exactly twice the number of real data points that
// are included.
//
// This class uses a ConstrainedRangeQuantileComputer object for computing
// quantile-like statistics. See class documentation for StatisticsAlgorithm for
// details regarding QuantileComputer classes.

template <class AccumType, class DataIterator, class MaskIterator = const bool*,
          class WeightsIterator = DataIterator>
class FitToHalfStatistics : public ConstrainedRangeStatistics<CASA_STATP> {
 public:
  const static AccumType TWO;

  // <src>value</src> is only used if <src>center</src>=CVALUE
  FitToHalfStatistics(
      FitToHalfStatisticsData::CENTER center = FitToHalfStatisticsData::CMEAN,
      FitToHalfStatisticsData::USE_DATA useData = FitToHalfStatisticsData::LE_CENTER,
      AccumType value = 0);

  // copy semantics
  FitToHalfStatistics(const FitToHalfStatistics<CASA_STATP>& other);

  ~FitToHalfStatistics() override;

  // copy semantics
  FitToHalfStatistics<CASA_STATP>& operator=(const FitToHalfStatistics<CASA_STATP>& other);

  // Clone this instance. Caller is responsible for deleting the returned
  // pointer.
  StatisticsAlgorithm<CASA_STATP>* clone() const override;

  // get the algorithm that this object uses for computing stats
  StatisticsData::ALGORITHM algorithm() const override { return StatisticsData::FITTOHALF; };

  // The median is just the center value, so none of the parameters to this
  // method are used.
  AccumType getMedian(std::shared_ptr<uint64_t> knownNpts = nullptr,
                      std::shared_ptr<AccumType> knownMin = nullptr,
                      std::shared_ptr<AccumType> knownMax = nullptr,
                      unsigned int binningThreshholdSizeBytes = 4096 * 4096,
                      bool persistSortedArray = false, unsigned int nBins = 10000) override;

  // <group>
  // In the following group of methods, if the size of the composite dataset
  // is smaller than <src>binningThreshholdSizeBytes</src>, the composite
  // dataset will be (perhaps partially) sorted and persisted in memory during
  // the call. In that case, and if <src>persistSortedArray</src> is true,
  // this sorted array will remain in memory after the call and will be used
  // on subsequent calls of this method when
  // <src>binningThreshholdSizeBytes</src> is greater than the size of the
  // composite dataset. If <src>persistSortedArray</src> is false, the sorted
  // array will not be stored after this call completes and so any subsequent
  // calls for which the dataset size is less than
  // <src>binningThreshholdSizeBytes</src>, the dataset will be sorted from
  // scratch. Values which are not included due to non-unity strides, are not
  // included in any specified ranges, are masked, or have associated weights
  // of zero are not considered as dataset members for quantile computations.
  // If one has a priori information regarding the number of points (npts)
  // and/or the minimum and maximum values of the data set, these can be
  // supplied to improve performance. Note however, that if these values are
  // not correct, the resulting median and/or quantile values will also not be
  // correct (although see the following notes regarding max/min). Note that
  // if this object has already had getStatistics() called, and the min and
  // max were calculated, there is no need to pass these values in as they
  // have been stored internally and will be used (although passing them
  // explicitly shouldn't hurt anything). If provided, npts, the number of
  // points falling in the specified ranges which are not masked and have
  // weights > 0, should be correct. <src>min</src> can be less than the true
  // minimum, and <src>max</src> can be greater than the true maximum, but for
  // best performance, these should be as close to the actual min and max as
  // possible (and ideally the actual min/max values of the data set).
  AccumType getMedianAndQuantiles(std::map<double, AccumType>& quantiles,
                                  const std::set<double>& fractions,
                                  std::shared_ptr<uint64_t> knownNpts = nullptr,
                                  std::shared_ptr<AccumType> knownMin = nullptr,
                                  std::shared_ptr<AccumType> knownMax = nullptr,
                                  unsigned int binningThreshholdSizeBytes = 4096 * 4096,
                                  bool persistSortedArray = false,
                                  unsigned int nBins = 10000) override;

  // get the median of the absolute deviation about the median of the data.
  AccumType getMedianAbsDevMed(std::shared_ptr<uint64_t> knownNpts = nullptr,
                               std::shared_ptr<AccumType> knownMin = nullptr,
                               std::shared_ptr<AccumType> knownMax = nullptr,
                               unsigned int binningThreshholdSizeBytes = 4096 * 4096,
                               bool persistSortedArray = false,
                               unsigned int nBins = 10000) override;

  // Get the specified quantiles. <src>fractions</src> must be between 0 and
  // 1, noninclusive.
  std::map<double, AccumType> getQuantiles(const std::set<double>& fractions,
                                           std::shared_ptr<uint64_t> knownNpts = nullptr,
                                           std::shared_ptr<AccumType> knownMin = nullptr,
                                           std::shared_ptr<AccumType> knownMax = nullptr,
                                           unsigned int binningThreshholdSizeBytes = 4096 * 4096,
                                           bool persistSortedArray = false,
                                           unsigned int nBins = 10000) override;
  // </group>

  // scan the dataset(s) that have been added, and find the min and max.
  // This method may be called even if setStatsToCaclulate has been called and
  // MAX and MIN has been excluded.
  void getMinMax(AccumType& mymin, AccumType& mymax) override;

  // scan the dataset(s) that have been added, and find the number of good
  // points. This method may be called even if setStatsToCaclulate has been
  // called and NPTS has been excluded. If setCalculateAsAdded(true) has
  // previously been called after this object has been (re)initialized, an
  // exception will be thrown.
  uint64_t getNPts() override;

  // reset object to initial state. Clears all private fields including data,
  // accumulators, global range. It does not affect the center type, center
  // value, or which "side" to use which were set at construction.
  void reset() override;

  // This class does not allow statistics to be calculated as datasets are
  // added, so an exception will be thrown if <src>c</src> is true.
  void setCalculateAsAdded(bool c) override;

  // Override base class method by requiring mean to be computed in addition
  // to what is added in stats if the requested center value is CMEAN.
  void setStatsToCalculate(std::set<StatisticsData::STATS>& stats) override;

 protected:
  // The range depends on the data, so it has to be determined again.
  void _addData() override {
    _doMedAbsDevMed = false;
    _rangeIsSet = false;
    _realMax.reset();
    _realMin.reset();
    ConstrainedRangeStatistics<CASA_STATP>::_addData();
  }

  StatsData<AccumType> _getInitialStats() const override;

  StatsData<AccumType> _getStatistics() override;

  inline StatsData<AccumType>& _getStatsData() override { return _statsData; }

  inline const StatsData<AccumType>& _getStatsData() const override { return _statsData; }

  // <group>
  // no weights, no mask, no ranges
  void _unweightedStats(StatsData<AccumType>& stats, uint64_t& ngood, LocationType& location,
                        const DataIterator& dataBegin, uint64_t nr,
                        unsigned int dataStride) override;

  // no weights, no mask
  void _unweightedStats(StatsData<AccumType>& stats, uint64_t& ngood, LocationType& location,
                        const DataIterator& dataBegin, uint64_t nr, unsigned int dataStride,
                        const DataRanges& ranges, bool isInclude) override;

  void _unweightedStats(StatsData<AccumType>& stats, uint64_t& ngood, LocationType& location,
                        const DataIterator& dataBegin, uint64_t nr, unsigned int dataStride,
                        const MaskIterator& maskBegin, unsigned int maskStride) override;

  void _unweightedStats(StatsData<AccumType>& stats, uint64_t& ngood, LocationType& location,
                        const DataIterator& dataBegin, uint64_t nr, unsigned int dataStride,
                        const MaskIterator& maskBegin, unsigned int maskStride,
                        const DataRanges& ranges, bool isInclude) override;
  // </group>

  void _updateDataProviderMaxMin(const StatsData<AccumType>& threadStats) override;

  // <group>
  // has weights, but no mask, no ranges
  void _weightedStats(StatsData<AccumType>& stats, LocationType& location,
                      const DataIterator& dataBegin, const WeightsIterator& weightsBegin,
                      uint64_t nr, unsigned int dataStride) override;

  void _weightedStats(StatsData<AccumType>& stats, LocationType& location,
                      const DataIterator& dataBegin, const WeightsIterator& weightsBegin,
                      uint64_t nr, unsigned int dataStride, const DataRanges& ranges,
                      bool isInclude) override;

  void _weightedStats(StatsData<AccumType>& stats, LocationType& location,
                      const DataIterator& dataBegin, const WeightsIterator& weightBegin,
                      uint64_t nr, unsigned int dataStride, const MaskIterator& maskBegin,
                      unsigned int maskStride) override;

  void _weightedStats(StatsData<AccumType>& stats, LocationType& location,
                      const DataIterator& dataBegin, const WeightsIterator& weightBegin,
                      uint64_t nr, unsigned int dataStride, const MaskIterator& maskBegin,
                      unsigned int maskStride, const DataRanges& ranges, bool isInclude) override;
  // </group>

 private:
  FitToHalfStatisticsData::CENTER _centerType;
  bool _useLower;
  AccumType _centerValue;
  StatsData<AccumType> _statsData;
  bool _doMedAbsDevMed{false}, _rangeIsSet{false};
  // these are the max and min for the real portion of the dataset
  std::shared_ptr<AccumType> _realMax{}, _realMin{};
  bool _isNullSet{false};
  // This is used for convenience and performance. It should always
  // be the same as the _range value used in the base
  // ConstrainedRangeStatistics object
  std::shared_ptr<std::pair<AccumType, AccumType>> _range;

  // get the min max of the entire (real + virtual) data set. Only
  // used for quantile computation
  void _getMinMax(std::shared_ptr<AccumType>& realMin, std::shared_ptr<AccumType>& realMax,
                  std::shared_ptr<AccumType> knownMin, std::shared_ptr<AccumType> knownMax);

  // get the min/max of the real portion only of the dataset
  void _getRealMinMax(AccumType& realMin, AccumType& realMax);

  void _setRange() override;
};

}  // namespace casacore

#ifndef CASACORE_NO_AUTO_TEMPLATES
#include <casacore/scimath/StatsFramework/FitToHalfStatistics.tcc>
#endif

#endif
