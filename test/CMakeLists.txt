find_package(
  Python3
  COMPONENTS Interpreter
  REQUIRED)

# Generate README test file from README.md
set(README_MD "${PROJECT_SOURCE_DIR}/README.md")
set(README_CPP "${CMAKE_CURRENT_BINARY_DIR}/readme_test.cpp")
set(GEN_SCRIPT "${CMAKE_CURRENT_SOURCE_DIR}/gen_readme_cpp.py")

add_custom_command(
  OUTPUT ${README_CPP}
  COMMAND ${Python3_EXECUTABLE} ${GEN_SCRIPT} ${README_MD} ${README_CPP}
  DEPENDS ${README_MD} ${GEN_SCRIPT}
  COMMENT "Generating README test from README.md")

# Add generated file to test sources
file(GLOB TESTS "*_utest.cpp")
list(APPEND TESTS ${README_CPP})

add_executable(ecor_tests ${TESTS})
target_include_directories(ecor_tests PRIVATE ${CMAKE_CURRENT_SOURCE_DIR})
target_link_libraries(ecor_tests PRIVATE ecor)
target_compile_definitions(ecor_tests PRIVATE ECOR_DEFAULT_ASSERT)
add_test(NAME ecor_tests COMMAND ecor_tests)

# Compile-time checks of a build without ECOR_DEFAULT_ASSERT
add_library(ecor_release_checks OBJECT
            ${CMAKE_CURRENT_SOURCE_DIR}/release_checks.cpp)
target_include_directories(ecor_release_checks
                           PRIVATE ${CMAKE_CURRENT_SOURCE_DIR})
target_link_libraries(ecor_release_checks PRIVATE ecor)

# Tasks in a program where only some files are built with exceptions. The file
# without them comes first: the linker keeps the first copy of a shared
# function.
if(NOT MSVC)
  add_executable(
    ecor_mixed_exceptions ${CMAKE_CURRENT_SOURCE_DIR}/mixed_exceptions_off.cpp
                          ${CMAKE_CURRENT_SOURCE_DIR}/mixed_exceptions_on.cpp)
  set_source_files_properties(
    ${CMAKE_CURRENT_SOURCE_DIR}/mixed_exceptions_off.cpp
    PROPERTIES COMPILE_OPTIONS -fno-exceptions)
  target_include_directories(ecor_mixed_exceptions
                             PRIVATE ${CMAKE_CURRENT_SOURCE_DIR})
  target_link_libraries(ecor_mixed_exceptions PRIVATE ecor)
  target_compile_definitions(ecor_mixed_exceptions PRIVATE ECOR_DEFAULT_ASSERT)
  add_test(NAME ecor_mixed_exceptions COMMAND ecor_mixed_exceptions)
endif()

# GDB pretty-printer tests (three-phase: gen → run → eval)
add_executable(ecor_gdb_test ${CMAKE_CURRENT_SOURCE_DIR}/gdb_test.cpp)
target_include_directories(ecor_gdb_test PRIVATE ${CMAKE_CURRENT_SOURCE_DIR})
target_link_libraries(ecor_gdb_test PRIVATE ecor)
target_compile_options(ecor_gdb_test PRIVATE -g -O0)
target_compile_definitions(ecor_gdb_test PRIVATE ECOR_DEFAULT_ASSERT)

find_program(GDB_EXECUTABLE gdb)
if(GDB_EXECUTABLE
   AND CMAKE_CXX_COMPILER_ID STREQUAL "GNU"
   AND CMAKE_SYSTEM_NAME STREQUAL "Linux")
  set(GDB_PPRINTER ${PROJECT_SOURCE_DIR}/pprinter.py)
  set(GDB_SCRIPT ${CMAKE_CURRENT_BINARY_DIR}/ecor_gdb_test.gdb)
  set(GDB_LOG ${CMAKE_CURRENT_BINARY_DIR}/ecor_gdb_test.log)

  add_test(NAME ecor_gdb_gen COMMAND ecor_gdb_test gen ${GDB_PPRINTER}
                                     ${GDB_SCRIPT} ${GDB_LOG})
  set_tests_properties(ecor_gdb_gen PROPERTIES FIXTURES_SETUP ecor_gdb_script)

  add_test(NAME ecor_gdb_run
           COMMAND ${GDB_EXECUTABLE} $<TARGET_FILE:ecor_gdb_test> -x
                   ${GDB_SCRIPT} --batch)
  set_tests_properties(
    ecor_gdb_run PROPERTIES FIXTURES_REQUIRED ecor_gdb_script FIXTURES_SETUP
                            ecor_gdb_log)

  add_test(NAME ecor_gdb_eval COMMAND ecor_gdb_test eval ${GDB_LOG})
  set_tests_properties(ecor_gdb_eval PROPERTIES FIXTURES_REQUIRED ecor_gdb_log)
else()
  message(STATUS "ecor_gdb_* tests need GCC and gdb on Linux, skipping them")
endif()
