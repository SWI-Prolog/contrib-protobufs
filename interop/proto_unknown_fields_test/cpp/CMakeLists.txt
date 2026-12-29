cmake_minimum_required(VERSION 3.20)
project(proto_unknown_test_cpp LANGUAGES CXX)

set(CMAKE_CXX_STANDARD 17)
set(CMAKE_CXX_STANDARD_REQUIRED ON)

# Try modern CMake config package first, then pkg-config, then legacy FindProtobuf.
find_package(protobuf CONFIG)
if(protobuf_FOUND)
  set(PROTOC_EXE protobuf::protoc)
  set(PROTOBUF_LIBS protobuf::libprotobuf)
  set(PROTOBUF_INCLUDE_DIRS "")
else()
  find_package(PkgConfig)
  if(PkgConfig_FOUND)
    pkg_check_modules(PROTOBUF protobuf)
  endif()
  if(PROTOBUF_FOUND)
    find_program(PROTOC_EXE NAMES protoc REQUIRED)
    set(PROTOBUF_LIBS ${PROTOBUF_LINK_LIBRARIES})
    set(PROTOBUF_INCLUDE_DIRS ${PROTOBUF_INCLUDE_DIRS})
  else()
    find_package(Protobuf REQUIRED)
    set(PROTOC_EXE ${Protobuf_PROTOC_EXECUTABLE})
    set(PROTOBUF_LIBS ${Protobuf_LIBRARIES})
    set(PROTOBUF_INCLUDE_DIRS ${Protobuf_INCLUDE_DIRS})
  endif()
endif()

# Shared .proto directory at ../proto relative to this CMakeLists.txt (cpp/).
get_filename_component(PROTO_ROOT "${CMAKE_CURRENT_SOURCE_DIR}/../proto" ABSOLUTE)

set(GEN_DIR "${CMAKE_CURRENT_BINARY_DIR}/generated")
file(MAKE_DIRECTORY "${GEN_DIR}")

set(PROTO_FILES
  "${PROTO_ROOT}/v2/item.proto"
  "${PROTO_ROOT}/v1/item.proto"
)

set(GENERATED_SRCS)
foreach(proto_file IN LISTS PROTO_FILES)
  file(RELATIVE_PATH rel_proto "${PROTO_ROOT}" "${proto_file}")
  string(REGEX REPLACE "\\.proto$" ".pb.cc" rel_cc "${rel_proto}")
  string(REGEX REPLACE "\\.proto$" ".pb.h" rel_h "${rel_proto}")
  set(out_cc "${GEN_DIR}/${rel_cc}")
  set(out_h "${GEN_DIR}/${rel_h}")

  add_custom_command(
    OUTPUT "${out_cc}" "${out_h}"
    COMMAND "${PROTOC_EXE}"
            "--proto_path=${PROTO_ROOT}"
            "--cpp_out=${GEN_DIR}"
            "${proto_file}"
    DEPENDS "${proto_file}"
    VERBATIM
  )
  list(APPEND GENERATED_SRCS "${out_cc}")
endforeach()

add_executable(test_unknown_field
  test_unknown_field.cpp
  ${GENERATED_SRCS}
)

target_include_directories(test_unknown_field PRIVATE
  "${GEN_DIR}"
  ${PROTOBUF_INCLUDE_DIRS}
)
target_link_libraries(test_unknown_field PRIVATE ${PROTOBUF_LIBS})
