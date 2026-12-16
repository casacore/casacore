set (tests
dConstraints
dLSQFit
tFitGaussian
tLinearFitSVD
tLSQaips
tLSQFit
tNonLinearFitLM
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
    add_executable (fittingtest
        test.cc
        tLSQFitConstraints.cc
        tLSQFitLinear.cc
    )
    add_pch_support(fittingtest)
    target_link_libraries(fittingtest PRIVATE casa_scimath Boost::unit_test_framework)
    add_test (fittingtest ${CMAKE_SOURCE_DIR}/cmake/cmake_assay ./fittingtest)
    add_dependencies(check fittingtest)
endif(Boost_FOUND)
