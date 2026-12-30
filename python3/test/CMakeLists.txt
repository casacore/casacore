add_library (tNumpyScalar MODULE tNumpyScalar.cc)
set_target_properties (tNumpyScalar PROPERTIES PREFIX "_" SUFFIX ".so")
target_link_libraries (tNumpyScalar casa_python3)
add_test (NAME tNumpyScalar
          COMMAND ${PYTHON3_EXECUTABLE} ${CMAKE_CURRENT_SOURCE_DIR}/tNumpyScalar.py
                  $<TARGET_FILE_DIR:tNumpyScalar>)
add_dependencies (check tNumpyScalar)
