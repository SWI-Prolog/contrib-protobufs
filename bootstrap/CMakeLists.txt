# `cmake -E env --modify` requires 3.25.  This file is only included if
# one of the *_PROTOBUFS_* options asks for it, so a default build is
# not affected by this requirement.
cmake_minimum_required(VERSION 3.25)

# Run `protoc` using our plugin (protoc-gen-swipl) on the *.proto files
# that come with protoc.  This uses the protoc binary release that is
# downloaded by ../CMakeLists.txt, which sets
#
#   - ${prog_protoc}      The protoc executable
#   - ${protoc_include}   Directory holding google/protobuf/*.proto
#
# This has been run on Debian GNU/Linux 12 (bookworm) and Fedora.
#
# The build is stratified.  Running the plugin requires a Prolog system
# that can load library(protobufs), i.e., protobufs.pl, protobufs.so and
# the libraries these need, notably library(filesex) from the clib
# package.  All this is available after the target `library_index`:
#
#   1. library_index          Prolog, the libraries, all foreign modules
#                             and the INDEX.pl files
#   2. protobufs_bootstrap    Run protoc to create the *_pb.pl files
#   3. protobufs_update_pb    Copy to the source (UPDATE_PROTOBUFS_PB)
#   4. library_qlf            Compile the library to .qlf (INSTALL_QLF)
#
# Step 4 must be last because it (re)writes the .qlf files the plugin
# loads and because it compiles the files updated by step 3.
#
# Note that DEPENDS needs the plain _name_ of a target.  ${target} is
# the value of a _variable_, which is typically undefined and thus
# silently adds nothing.

set(gen_pb_dir "${CMAKE_CURRENT_BINARY_DIR}/gen_pb/include")
set(prog_protoc_gen_swipl "${CMAKE_CURRENT_SOURCE_DIR}/protoc-gen-swipl")
set(src_pb_dir "${CMAKE_CURRENT_SOURCE_DIR}/gen_pb/include")
# The generated files that are part of the source because protoc-gen-swipl
# needs them.  Relative to ${src_pb_dir}, without the _pb.pl.
set(src_pb_stems
    google/protobuf/descriptor
    google/protobuf/compiler/plugin)

file(MAKE_DIRECTORY "${gen_pb_dir}")

# protoc-gen-swipl is started by protoc using `env swipl`: make sure to
# find the one from this build and have it use our build home.
set(run_env ${CMAKE_COMMAND} -E env
    "SWI_HOME_DIR=${SWIPL_BUILD_HOME}"
    --modify "PATH=path_list_prepend:$<TARGET_FILE_DIR:swipl>"
    --)
set(run_swipl ${run_env} $<TARGET_FILE:swipl> -f none --no-packs
    --on-error=status)

# What we need to run library(protobufs).  `library_index` is a custom
# target, which merely ensures the correct order.  The others also cause
# the output to be recreated if they change.
set(protobufs_deps
    core library_index plugin_protobufs
    "${CMAKE_CURRENT_SOURCE_DIR}/../protobufs.pl")
set(plugin_deps ${protobufs_deps} "${prog_protoc_gen_swipl}")
if(NOT UPDATE_PROTOBUFS_PB)
  # If we update these files we would never be up to date
  foreach(stem ${src_pb_stems})
    list(APPEND plugin_deps "${src_pb_dir}/${stem}_pb.pl")
  endforeach()
endif()

# As of version 36.2, the *.proto files are:
# c_sharp_features
# any              c_sharp_features java_features          timestamp
# api              duration         json_enumvalue_options type
# cpp_features     empty            json_options           wrappers
# cpp_file_options field_mask       source_context
# cpp_options      go_features      struct

file(GLOB_RECURSE proto_files RELATIVE "${protoc_include}"
     "${protoc_include}/*.proto")
if(NOT proto_files)
  message(FATAL_ERROR "No .proto files below ${protoc_include}")
endif()

set(generated)			# files created by default
set(initial)			# files for the initial bootstrap

foreach(proto IN LISTS proto_files)
  string(REGEX REPLACE "[.]proto$" "" stem "${proto}")
  string(REPLACE "/" "_" flat "${stem}")
  set(in_proto "${protoc_include}/${proto}")
  set(out_pb   "${gen_pb_dir}/${stem}_pb.pl")
  set(out      "${gen_pb_dir}/${proto}")   # Base for the other outputs

  cmake_path(GET out PARENT_PATH out_dir)
  file(MAKE_DIRECTORY "${out_dir}")

  add_custom_command(
    COMMENT "protoc ${proto} -> ${proto}.wire"
    OUTPUT "${out}.wire"
    COMMAND "${prog_protoc}"
            "--proto_path=${protoc_include}"
            "--include_imports"
            "--descriptor_set_out=${out}.wire"
            "${in_proto}"
    DEPENDS "${prog_protoc}" "${in_proto}"
    VERBATIM
  )

  # protoc derives the name of the output from the name of the .proto
  # file relative to --proto_path.  The compare_files verifies the file
  # is created where we expect it.
  add_custom_command(
    COMMENT "protoc ${proto} -> ${stem}_pb.pl"
    OUTPUT "${out_pb}"
    COMMAND ${run_env}
            "${prog_protoc}"
            "--proto_path=${protoc_include}"
            "--swipl_out=${gen_pb_dir}"
            "--plugin=protoc-gen-swipl=${prog_protoc_gen_swipl}"
            "${in_proto}"
    COMMAND ${CMAKE_COMMAND} -E compare_files "${out_pb}" "${out_pb}"
    DEPENDS "${prog_protoc}" "${in_proto}" ${plugin_deps}
    VERBATIM
  )

  list(APPEND generated "${out}.wire" "${out_pb}")

  add_test(NAME "protobufs:protobufs_bootstrap_${flat}"
    COMMAND $<TARGET_FILE:swipl>
           -p foreign=
           -f none
           --no-packs
           --on-error=status
           -s "${CMAKE_CURRENT_SOURCE_DIR}/test_protobufs_bootstrap.pl"
           -g "test_protobufs_bootstrap:test_protobufs_bootstrap('${out}.wire')"
           -g "test_protobufs_bootstrap"
           -t halt
  )

  # The remainder is needed only for an initial bootstrap.

  add_custom_command(
    COMMENT "wire_to_wiredump ${proto}"
    OUTPUT "${out}.wiredump"
    COMMAND "${prog_protoc}"
            "--proto_path=${protoc_include}"
            --decode=google.protobuf.FileDescriptorSet
            google/protobuf/descriptor.proto
            < "${out}.wire"
            > "${out}.wiredump"
    DEPENDS "${prog_protoc}" "${out}.wire"
    VERBATIM
  )

  add_custom_command(
    COMMENT "wire_to_wirerawdump ${proto}"
    OUTPUT "${out}.wirerawdump"
    COMMAND "${prog_protoc}"
            --decode_raw
            < "${out}.wire"
            > "${out}.wirerawdump"
    DEPENDS "${prog_protoc}" "${out}.wire"
    VERBATIM
  )

  add_custom_command(
    COMMENT "wire_to_segment ${proto}"
    OUTPUT "${out}.segment"
    COMMAND ${run_swipl}
            "${CMAKE_CURRENT_SOURCE_DIR}/descriptor_proto.pl"
            < "${out}.wire"
            > "${out}.segment"
    DEPENDS ${protobufs_deps}
            "${out}.wire"
            "${CMAKE_CURRENT_SOURCE_DIR}/descriptor_proto.pl"
            "${CMAKE_CURRENT_SOURCE_DIR}/descriptor_proto_expand.pl"
    VERBATIM
  )

  add_custom_command(
    COMMENT "wiredump_to_parse ${proto}"
    OUTPUT "${out}.parse"
    COMMAND ${run_swipl}
            -g "parse_wiredump('${out}.wiredump')"
            -t halt
            "${CMAKE_CURRENT_SOURCE_DIR}/parse_descriptor_proto_dump.pl"
            > "${out}.parse"
    DEPENDS ${protobufs_deps}
            "${out}.wiredump"
            "${CMAKE_CURRENT_SOURCE_DIR}/parse_descriptor_proto_dump.pl"
    VERBATIM
  )

  list(APPEND initial
       "${out}.wiredump" "${out}.wirerawdump" "${out}.segment" "${out}.parse")
endforeach()

add_custom_target(protobufs_bootstrap ALL DEPENDS ${generated})

# Test passing multiple files to a single protoc call and loading the result.
add_test(NAME "protobufs:protoc_multiple_files"
  COMMAND ${CMAKE_COMMAND}
	  "-DSWIPL=$<TARGET_FILE:swipl>"
	  "-DHOME=${SWIPL_BUILD_HOME}"
	  "-DPROTOC=${prog_protoc}"
	  "-DPLUGIN=${prog_protoc_gen_swipl}"
	  "-DPROTO_DIR=${CMAKE_CURRENT_SOURCE_DIR}/../interop"
	  "-DPROTOC_INCLUDE=${protoc_include}"
	  "-DOUT=${CMAKE_CURRENT_BINARY_DIR}/multiple_files"
	  -P "${CMAKE_CURRENT_SOURCE_DIR}/test_multiple_files.cmake")

# Not part of `ALL`.  Run using `ninja protobufs_initial_bootstrap`.  Note
# that the Prolog scripts are based on the protobuf descriptors of protoc
# 3.6.1.  They fail on .proto files that use more recent features.
#
# Targets that share generated files must be ordered explicitly.  Without,
# parallel make may create the shared files twice.
add_custom_target(protobufs_initial_bootstrap DEPENDS ${initial})
add_dependencies(protobufs_initial_bootstrap protobufs_bootstrap)

if(INSTALL_QLF)
  add_dependencies(library_qlf protobufs_bootstrap)
endif()

if(UPDATE_PROTOBUFS_PB)
  # Must run after _all_ files are generated because the plugin loads the
  # files we are about to replace through the symlinks in the build home.

  set(check_goals)
  set(copy_commands)
  foreach(stem ${src_pb_stems})
    list(APPEND check_goals -g "ensure_loaded('${gen_pb_dir}/${stem}_pb.pl')")
    list(APPEND copy_commands
	 COMMAND ${CMAKE_COMMAND} -E copy
		 "${gen_pb_dir}/${stem}_pb.pl" "${src_pb_dir}/${stem}_pb.pl")
  endforeach()

  set(stamp "${CMAKE_CURRENT_BINARY_DIR}/update_pb.stamp")
  add_custom_command(
    COMMENT "Update *_pb.pl files in ${src_pb_dir}"
    OUTPUT "${stamp}"
    COMMAND ${run_swipl} -g "use_module(library(protobufs))"
	    ${check_goals} -t halt
    ${copy_commands}
    COMMAND ${CMAKE_COMMAND} -E touch "${stamp}"
    DEPENDS ${generated}
    VERBATIM
  )
  add_custom_target(protobufs_update_pb ALL DEPENDS "${stamp}")
  add_dependencies(protobufs_update_pb protobufs_bootstrap)
  if(INSTALL_QLF)
    add_dependencies(library_qlf protobufs_update_pb)
  endif()
endif()
