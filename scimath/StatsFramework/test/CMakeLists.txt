set (tests
tBiweightStatistics
tChauvenetCriterionStatistics
tClassicalStatistics
tFitToHalfStatistics
tHingesFencesStatistics
tStatisticsAlgorithmFactory
tStatisticsTypes
tStatisticsUtilities
tStatsHistogram
tZScoreCalculator
)

foreach (test ${tests})
    add_executable (${test} ${test}.cc)
    add_pch_support(${test})
    target_link_libraries (${test} casa_scimath)
    add_test (${test} ${CMAKE_SOURCE_DIR}/cmake/cmake_assay ./${test})
    add_dependencies(check ${test})
endforeach (test)

find_package(Boost 1.73 COMPONENTS unit_test_framework)
if(Boost_FOUND)
    add_executable (statsframeworktest
        test.cc
        tStatsFramework.cc
    )
    add_pch_support(statsframeworktest)
    target_link_libraries(statsframeworktest PRIVATE casa_scimath Boost::unit_test_framework)
    add_test (statsframeworktest ${CMAKE_SOURCE_DIR}/cmake/cmake_assay ./statsframeworktest)
    add_dependencies(check statsframeworktest)
endif(Boost_FOUND)
