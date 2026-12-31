set (tests
tFit2D
tLatticeAddNoise
tLatticeApply
tLatticeApply2
tLatticeConvolver
tLatticeFFT
tLatticeFit
tLatticeFractile
tLatticeHistograms
tLatticeMathUtil
tLatticeSlice1D
tLatticeStatistics
tLatticeStatsDataProvider
tLatticeTwoPtCorr
)

foreach (test ${tests})
    add_executable (${test} ${test}.cc)
    add_pch_support(${test})
    target_link_libraries (${test} casa_lattices)
    add_test (${test} ${CMAKE_SOURCE_DIR}/cmake/cmake_assay ./${test})
    add_dependencies(check ${test})
endforeach (test)

find_package(Boost 1.73 COMPONENTS unit_test_framework)
if(Boost_FOUND)
    add_executable (latticemathtest
        test.cc
        tLatticeStatisticsMaskedPlane.cc
    )
    add_pch_support(latticemathtest)
    target_link_libraries(latticemathtest PRIVATE casa_lattices Boost::unit_test_framework)
    add_test (latticemathtest ${CMAKE_SOURCE_DIR}/cmake/cmake_assay ./latticemathtest)
    add_dependencies(check latticemathtest)
endif(Boost_FOUND)
