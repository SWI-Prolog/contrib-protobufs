# Verify that `protoc --swipl_out=dir file ...` creates a _pb.pl file for
# each of the files and that we can load the result.

cmake_minimum_required(VERSION 3.25)

file(REMOVE_RECURSE "${OUT}")
file(MAKE_DIRECTORY "${OUT}")
cmake_path(GET SWIPL PARENT_PATH bindir)
set(ENV{SWI_HOME_DIR} "${HOME}")
set(ENV{PATH} "${bindir}:$ENV{PATH}")

execute_process(
    COMMAND "${PROTOC}" "-I${PROTO_DIR}" "-I${PROTOC_INCLUDE}"
	    "--swipl_out=${OUT}" "--plugin=protoc-gen-swipl=${PLUGIN}"
	    addressbook.proto addressbook2.proto google/protobuf/timestamp.proto
    COMMAND_ERROR_IS_FATAL ANY)

foreach(file addressbook addressbook2 google/protobuf/timestamp)
  if(NOT EXISTS "${OUT}/${file}_pb.pl")
    message(FATAL_ERROR "${file}_pb.pl was not created")
  endif()
endforeach()

execute_process(
    COMMAND "${SWIPL}" -f none --no-packs --on-error=status --on-warning=status
	    -g "use_module(library(protobufs))"
	    -g "ensure_loaded('${OUT}/addressbook_pb.pl')"
	    -g "protobuf_serialize_to_codes(#{people:[#{id:1234,name:\"John Doe\"}]},'tutorial.AddressBook',Codes),protobuf_parse_from_codes(Codes,'tutorial.AddressBook',Term),get_dict(people,Term,[P]),get_dict(id,P,1234)"
	    -t halt
    COMMAND_ERROR_IS_FATAL ANY)
