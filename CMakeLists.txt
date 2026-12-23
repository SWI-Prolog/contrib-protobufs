cmake_minimum_required(VERSION 3.15)
project(swipl-protobufs)

AC_CHECK_HEADERS(sys/types.h)

# TODO: avoid the need for including PrologPackage, by
#       using the macro mentioned in
#       https://github.com/SWI-Prolog/swipl-devel/pull/1598#issuecomment-7243907656

include(../cmake/PrologPackage.cmake)

configure_file(config.h.cmake config.h)

# The following test requires installing packages:
#    python3-protobuf
#    protobuf-compiler
# libprotobuf-devel (or protobuf-devel)
# (TODO: get libprotobuf-devel from github)
# See bootstrap/README.md for additional needed packages
option(TEST_PROTOBUFS_PROTOC
       "Run tests that require the protobufs compiler (protoc)"
       OFF)
# If the protoc version changes and adds/changes some fields,
# the following will rebuild the *_pb.pl files that protoc-gen-swipl
# needs. See bootstrap/README.md for more details.
option(BUILD_PROTOBUFS_PROTOC
       "Build the protobufs compiler plugin (protoc-gen-swipl)"
       OFF)
option(UPDATE_PROTOBUFS_PB
       "Copy the generated *_pb.pl files from the build tree to the source tree"
       OFF)
option(TEST_PROTOBUFS_INTEROP
       "Run tests that require the protobufs compiler (protoc) and the protobuf libraries for Python and C++"
       OFF)

# download protoc from
# https://github.com/protocolbuffers/protobuf/releases?q=v36.2
# TODO: also check for C++ required files for testing interoperability
#       - currently, the tests will just fail if the required files are missing.

# ********************************************************
# *** CHANGE THE FOLLOWING FOR A NEW VERSION OF PROTOC ***
# ********************************************************
# (plus the comment in bootstrap/README.md)

set(PROTOC_VERSION "36.2")
# The hash is for ${protoc_url}, below
set(PROTOC_HASH SHA256=121f6c7afe1d4d0e3ea6aab9432038599250134cbf4474cb1167d2c7decd4278)

if((BUILD_TESTING AND TEST_PROTOBUFS_PROTOC) OR
   BUILD_PROTOBUFS_PROTOC OR
   UPDATE_PROTOBUFS_PB)
  include(FetchContent)

  # TODO: check that this is a Linux system

  set(download_name "download_protobuf_compiler")
  set(protoc_zip_file "protoc-${PROTOC_VERSION}-linux-x86_64.zip")
  set(protoc_url "https://github.com/protocolbuffers/protobuf/releases/download/v${PROTOC_VERSION}/${protoc_zip_file}")
  # For downloading protobuf version's source tarball:
  set(protobuf_url "https://github.com/protocolbuffers/protobuf/releases/download/v${PROTOC_VERSION}/protobuf-${PROTOC_VERSION}.tar.gz")

  set(download_base "${FETCHCONTENT_BASE_DIR}/${download_name}-src")
  message(STATUS "Downloading ${download_name} from ${protoc_url} to ${download_basse}")
  FetchContent_Declare(
    "${download_name}"
    DOWNLOAD_EXTRACT_TIMESTAMP ON
    URL "${protoc_url}"
    URL_HASH "${PROTOC_HASH}"
  )
  FetchContent_MakeAvailable("${download_name}")
  set(prog_protoc "${download_base}/bin/protoc")
endif()

swipl_plugin(
    protobufs
    C_SOURCES protobufs.c
    C_INCLUDE_DIR "${CMAKE_CURRENT_BINARY_DIR}"
    MODULE protobufs
    PL_GENERATED_LIBRARIES protobufs
    PL_LIBS protobufs.pl)

add_dependencies(protobufs plugin_protobufs)  # TODO: does this make protobufs depend on protobufs.so?

add_subdirectory(bootstrap)

block(SCOPE_FOR VARIABLES)
  set(INSTALL_QLF OFF)

  swipl_plugin(
    protoc-gen-swipl
    PL_LIB_SUBDIR protobufs
    PL_LIBS bootstrap/protoc-gen-swipl
    MODULE protobufs
    PL_GENERATED_LIBRARIES protobufs
  )

  swipl_plugin(
    protoc-include-pb
    PL_LIB_SUBDIR protobufs/include/google/protobuf
    PL_LIBS       bootstrap/gen_pb/include/google/protobuf/descriptor_pb.pl
    PL_LIB_SUBDIR protobufs/include/google/protobuf/compiler
    PL_LIBS       bootstrap/gen_pb/include/google/protobuf/compiler/plugin_pb.pl
  )

  add_dependencies(protoc-gen-swipl plugin_protobufs)
  # add_dependencies(protoc-gen-swipl plugin_protoc-include-pb)  # TODO:

endblock()

swipl_examples(
               some_message.proto
               some_message.py
               eventually_implies.pl
               )
swipl_examples(
               demo/README.md
               demo/Makefile
               demo/foo.cpp
               demo/pb_vector.proto
               demo/vector_demo.pl
               SUBDIR demo
               )
swipl_examples(
               interop/README.md
               interop/Makefile
               interop/addressbook.proto
               interop/addressbook2.proto
               interop/addressbook.pl
               interop/test.proto
               interop/test2.proto
               interop/test2b.proto
               interop/test_read.cc
               interop/test_read.py
               interop/test_interop.pl
               interop/test_templates.pl
               interop/test_write.cc
               interop/test_write.py
               # TODO: the following should go into a subdir (see following stanza):
                 interop/google/protobuf/unittest_import.proto
                 interop/google/protobuf/unittest.proto
                 interop/google/protobuf/unittest_import_public.proto
               SUBDIR interop
              )
# TODO: the following gets an error due to target name containing a "/":
# swipl_examples(
#                interop/google/protobuf/unittest_import.proto
#                interop/google/protobuf/unittest.proto
#                interop/google/protobuf/unittest_import_public.proto
#                SUBDIR interop/google/protobuf
#               )
swipl_examples(
                bootstrap/README.md
                bootstrap/common.mk
                # The following aren't included because they're mainly
                #   for creating protoc and may disappear when the full
                #   bootstrap is operational:
                # bootstrap/descriptor_proto_expand.pl
                # bootstrap/descriptor_proto.pl
                # bootstrap/Makefile
                # bootstrap/parse_descriptor_proto_dump.pl
                # # bootstrap/gen_pb/** (subdir)
                # bootstrap/protoc-gen-swipl
                # bootstrap/tests.pl
                SUBDIR bootstrap
               )

# For testing segments and bootstrap:

set(gen_pb_binary_dir "${CMAKE_CURRENT_BINARY_DIR}/bootstrap/gen_pb")

# TODO: move tests to appropriate sub-directories
test_libs(protobufs
          TEST_FILES
              golden_message.2.3.0 golden_message.2.5.0
              eventually_implies.pl
              test_interop.sh
              test_demo.sh
              some_message.proto
              some_message.py
              test_protobufs.pl
          TEST_DIRS
              bootstrap demo interop
              )

pkg_doc(protobufs
        SECTION
            protobufs_overview.md
            SOURCE protobufs.pl protobufspl.tex)

find_program(PROG_PROTOC protoc)
find_program(PKG_CONFIG pkg-config)

# TODO: check minimal versions of protoc, python3, pip protobuf

find_package(Python COMPONENTS Interpreter)
if(Python_Interpreter_FOUND)
  # Check that package python3-protobuf or equivalent
  # has been installed, for the interopability tests.
  execute_process(COMMAND ${Python_EXECUTABLE} -c "from google.protobuf import descriptor_pb2"
    RESULT_VARIABLE python3_protobuf
    OUTPUT_VARIABLE python3_protobuf_output
    ERROR_QUIET)
endif()

# TODO: install the necessary C++ development files

# TODO: The protobuf tests leave stuff in the source directories
#       These can be removed by:
#           for d in interop demo bootstrap; do make -C $d clean; done
#          (also: "git clean -dxf", but that's dangerous)
if(BUILD_TESTING AND TEST_PROTOBUFS_PROTOC)
 # TODO: the following tests are turned off until their Makefiles
 #       are converted to cmake.
 if(TEST_PROTOBUFS_INTEROP)
  if(PROG_PROTOC AND PKG_CONFIG AND "${python3_protobuf}" EQUAL "0")
      add_test(NAME "${SWIPL_PKG}:bootstrap"
               COMMAND cmake -E env PROG_SWIPL=${PROG_SWIPL}
                                    CMAKE_CURRENT_SOURCE_DIR=${CMAKE_CURRENT_SOURCE_DIR}
                 ${CMAKE_CURRENT_SOURCE_DIR}/test_bootstrap.sh
                 ${PROG_SWIPL} ${CMAKE_CURRENT_SOURCE_DIR}/bootstrap)
      if(USE_GMP)
          add_test(NAME "${SWIPL_PKG}:interop"
                   COMMAND cmake -E env PROG_SWIPL=${PROG_SWIPL}
                                        CMAKE_CURRENT_SOURCE_DIR=${CMAKE_CURRENT_SOURCE_DIR}
                     ${CMAKE_CURRENT_SOURCE_DIR}/test_interop.sh ${PROG_SWIPL} ${CMAKE_CURRENT_SOURCE_DIR}/interop)
      else()
          message(WARNING "${SWIPL_PKG}:interop skipped because it needs GMP")
      endif()
      add_test(NAME "${SWIPL_PKG}:demo"
               COMMAND cmake -E env PROG_SWIPL=${PROG_SWIPL}
                                    CMAKE_CURRENT_SOURCE_DIR=${CMAKE_CURRENT_SOURCE_DIR}
                 ${CMAKE_CURRENT_SOURCE_DIR}/test_demo.sh ${PROG_SWIPL} ${CMAKE_CURRENT_SOURCE_DIR}/demo)
  else()
      message(WARNING "Some ${SWIPL_PKG} tests not run because of missing pkg-config, protoc, or python/protobuf")
      message(WARNING "See demo/README.md for how to set up the build and test environment")
      message(WARNING "pkg-config: ${PKG_CONFIG}")
      message(WARNING "protoc: ${PROG_PROTOC}")
      message(WARNING "python3_protobuf: ${python3_protobuf}")
  endif()
 endif()
else()
  if(BUILD_TESTING)
    # message(WARNING "Some ${SWIPL_PKG} tests not run because TEST_PROTOBUFS_PROTOC not set")
  endif()
endif()
