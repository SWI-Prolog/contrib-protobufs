# Bootstrap the protoc plugin

# *** This file is obsolete and has been replaced by CMakeLists.txt
#     TODO: Delete this file.

# README.md for more details.

# Assumes that this is a submodule of
# git@github.com:SWI-Prolog/swipl-devel.git and that the swipl
# executable has been built (see ../../../CMAKE.md).

# Assumes that you have downloaded
# https://github.com/protocolbuffers/protobuf (or
# git@github.com:protocolbuffers/protobuf.git) and built it following
# the instructions. If you prefer to install (either by installing
# the package `protobuf-compiler` the main Ubuntu or Debian
# respository, or from
# https://developers.google.com/protocol-buffers/docs/downloads), that
# should work with some tweaking of things like PROTOC.

# Assumption: protoc and swipl are in your $PATH ... you can override
# these by setting PROTOC= or PROG_SWIPL= when envoking "make".

# This has been run on Ubuntu 20.0.4. It will probably run on other
# Linuxes.  It has not been tried on Windows, except to ensure that
# the C code compiles with MSVC.

# Many of the rules at the end of this Makefile are for development
# and will eventually be removed.

# For naming conventions - see README.md section "descriptor.proto and friends"

# Flow of commands / files:
#   for F in compiler/plugin descritor:
#     protoc <$F.proto     >$F.proto.wire
#     protoc --decode      <$F.proto.wire     >$F.proto.wiredump
#     protoc --decode_raw  <$F.proto.wire     >$F.proto.wirerawdump
#     swipl parse_wiredump <$F.proto.wiredump >$F.proto.parse
#     protoc               <$R.proto          >$F_pb.pl

MAKEFLAGS=--warn-undefined-variables

include common.mk

.SUFFIXES: .proto .pl .py .wire .wiredump .wirerawdump .segment

# You may not want to do .DELETE_ON_ERROR because it can be useful to
# see how far a failed computation progressed (e.g., from protoc-gen-swipl)
.DELETE_ON_ERROR: # Any non-zero return code deletes the target file(s)

# TODO: reinstate test_segment_messages
.PHONY: FORCE clean docs test # test_segment_messages

# See bootstrap.sh for the default goals.
.DEFAULT_GOAL=

# TODO: remove test goal? Better to use ctest
# TODO: reinsstate test_segment_messages
test: FORCE # test_segment_messages $(PROTOC_GEN_PROLOG_PB)/include/google/protobuf/descriptor.proto.segment FORCE

check_vars:
	@echo "BUILD_BIN_DIR=           $(BUILD_BIN_DIR)"
	@echo "PROG_SWIPL=              $(PROG_SWIPL)"
	@echo "PROG_PROTOC=             $(PROG_PROTOC)"
	@echo "PROTOC_INCLUDE=          $(PROTOC_INCLUDE)"
	@echo "PROTOC_I=                $(PROTOC_I)"
	@echo "PROTOC_GEN_PROLOG_PB=    $(PROTOC_GEN_PROLOG_PB)"
	@echo "PATH_WITH_SWIPL=         $(PATH_WITH_SWIPL)"
	@echo "CMAKE_CURRENT_SOURCE_DIR=$(CMAKE_CURRENT_SOURCE_DIR)"
	@echo "CMAKE_CURRENT_BINARY_DIR=$(CMAKE_CURRENT_BINARY_DIR)"
	@echo "PATH=                    $(PATH)"
	@echo "FETCHCONTENT_BASE_DIR=   $(FETCHCONTENT_BASE_DIR)"
	@echo "(end of variables)"

# See https://swi-prolog.discourse.group/t/is-anyone-using-the-protobufs-compiler-plug-in-it-doesnt-do-the-right-thing-for-package-and-import/9877

$(CMAKE_CURRENT_BINARY_DIR_PB)%_pb.pl: $(CMAKE_CURRENT_SOURCE_DIR_PB)%.proto protoc-gen-swipl
	@echo Generating $@ from $< with outdir_pb $(CMAKE_CURRENT_BINARY_DIR_PB)
	PATH=$(PATH_WITH_SWIPL) $(PROG_PROTOC) $(PROTOC_I) --swipl_out=':$(CMAKE_CURRENT_BINARY_DIR_PB)' \
		--plugin=protoc-gen-swipl=$(realpath protoc-gen-swipl) $<
	@# If the "package" declaration in $< is not relative to
	@# $(CMAKE_CURRENT_BINARY_DIR), or if the path to the source does not match the
	@# "package" declaration, then the _pb.pl file will be created
	@# somewhere other than expected.
	@test -f $@ || { echo "Error: $@ was not created"; exit 1; }

$(CMAKE_CURRENT_BINARY_DIR_PB)/google/protobuf/compiler/plugin_pb.pl: $(CMAKE_CURRENT_BINARY_DIR_PB)/google/protobuf/descriptor_pb.pl

# The following don't seem to work
# $(PROTOC_GEN_PROLOG_PB)/include/google/protobuf/descriptor_pb.pl: $(CMAKE_CURRENT_BINARY_DIR)/bootstrap/downloads/include/google/protobuf/compiler/google/protobuf/descriptor_pb.pl
# 	cp -p $< $@
#
# $(PROTOC_GEN_PROLOG_PB)/include/google/protobuf/compiler/plugin_pb.pl: $(CMAKE_CURRENT_BINARY_DIR)/bootstrap/downloads/include/google/protobuf/compiler/google/protobuf/compiler/plugin_pb.pl
# 	cp -p $< $@

%.qlf: %.pl
	@# --undefined is for double-checking
	$(PROG_SWIPL) --undefined=error --verbose=false \
		-p protobuf='library(ext/protobufs/protobufs/gen_pb)/include' \
		-o $*.qlf -c $*.pl

%_pb2.py: %.proto
	PATH=$(PATH_WITH_SWIPL) $(PROG_PROTOC) --version
	PATH=$(PATH_WITH_SWIPL) $(PROG_PROTOC) $(PROTOC_I) -v--python_out=$(PROTOC_GEN_PROLOG_PB) \
		$(subst $(PROTOC_INCLUDE)/,,$<)

$(CMAKE_CURRENT_BINARY_DIR_PB)%_pb2.pl: $(CMAKE_CURRENT_SOURCE_DIR_PB)%.proto protoc-gen-swipl
	@echo Generating $@ from $< with outdir_pb $(CMAKE_CURRENT_BINARY_DIR_PB)
	PATH=$(PATH_WITH_SWIPL) $(PROG_PROTOC) --version
	PATH=$(PATH_WITH_SWIPL) $(PROG_PROTOC) $(PROTOC_I) --python_out=$(PROTOC_GEN_PROLOG_PB) \
		$(subst $(PROTOC_INCLUDE)/,,$<)

%.proto.wire: %.proto $(PROG_PROTOC)
	PATH=$(PATH_WITH_SWIPL) $(PROG_PROTOC) --version
	PATH=$(PATH_WITH_SWIPL) $(PROG_PROTOC) --proto_path=$(PROTOC_INCLUDE) --include_imports --descriptor_set_out=$@ $<

# Run the protobuf_segment_messages test.
# See also rules descriptor.proto.wirerawdump, descriptor.proto.wiredump
test_segment_messages: \
            $(PROTOC_GEN_PROLOG_PB)/include/google/protobuf/descriptor.proto.wire \
            tests.pl
	$(PROG_SWIPL) -g "test_segment_messages('$(PROTOC_GEN_PROLOG_PB)/include/google/protobuf/descriptor.proto.wire')" -g halt tests.pl

%.proto.wiredump: %.proto.wire $(PROG_PROTOC)
	PATH=$(PATH_WITH_SWIPL) $(PROG_PROTOC) --version
	PATH=$(PATH_WITH_SWIPL) $(PROG_PROTOC) --proto_path=$(PROTOC_INCLUDE) \
		--decode=google.protobuf.FileDescriptorSet \
		google/protobuf/descriptor.proto \
		<$*.proto.wire >$@

%.proto.segment: %.proto.wire descriptor_proto.pl descriptor_proto_expand.pl
	$(PROG_SWIPL) descriptor_proto.pl <$*.proto.wire >$@

%.proto.parse: %.proto.wiredump parse_descriptor_proto_dump.pl
	$(PROG_SWIPL) -g "parse_wiredump('$*.proto.wiredump')" \
		-g halt parse_descriptor_proto_dump.pl >$@

%.proto.wirerawdump: %.proto.wire
	$(PROG_PROTOC) --decode_raw <$*.proto.wire >$@

clean:
	$(RM) -r foo *.tmp *.o *.pb.cc *.pb.h *_pb2.py *_pb.pl *_pb0.pl doc/ ../TAGS \
		$(PROTOC_GEN_PROLOG_PB)/include/google/protobuf/*.proto.parse \
		$(PROTOC_GEN_PROLOG_PB)/include/google/protobuf/*.proto.segment \
		$(PROTOC_GEN_PROLOG_PB)/include/google/protobuf/*.proto.wire \
		$(PROTOC_GEN_PROLOG_PB)/include/google/protobuf/*.proto.wiredump \
		$(PROTOC_GEN_PROLOG_PB)/include/google/protobuf/*.proto.wirerawdump \
		$(PROTOC_GEN_PROLOG_PB)/include/google/protobuf/compiler/*_pb2.py \
		$(PROTOC_GEN_PROLOG_PB)/include/google/protobuf/compiler/*.proto.parse \
		$(PROTOC_GEN_PROLOG_PB)/include/google/protobuf/compiler/*.proto.segment \
		$(PROTOC_GEN_PROLOG_PB)/include/google/protobuf/compiler/*.proto.wire \
		$(PROTOC_GEN_PROLOG_PB)/include/google/protobuf/compiler/*.proto.wiredump \
		$(PROTOC_GEN_PROLOG_PB)/include/google/protobuf/compiler/*.proto.wirerawdump \
		$(PROTOC_GEN_PROLOG_PB)/include/google/protobuf/compiler/*_pb2.py \
		__pycache__
	git clean -ndxf  # Should find nothing.
	git status -s

# For testing: this is what the build does.

.PHONY: ctest_protobufs
ctest_protobufs:
	@# $(PROG_SWIPL) "-p" "foreign=" "-f" "none" "--no-packs" "-s" ../test_protobufs.pl "-g" "test_protobufs" "-t" "halt"
	@# And ../CMakeLists.txt runs the others
	@# The following command runs everything (assuming that directory "build" exists):
	cd ../../../build && cmake -G Ninja .. && ninja && ctest  -j5 -R protobufs

.PHONY: test_protobufs
test_protobufs:
	cd .. && $(PROG_SWIPL) -g run_tests -t halt test_protobufs.pl

# For looking at the generated documentation.  This assumes that
# you're working in ~/src/contrib-protobufs and that there's also
# ~/src/swipl-devel (and you might wish to stash
# ~/src/swipl-devel/packages/protobufs somewhere).
# Also, cmake doesn't seem to play nicely with symlinks,
# so we can't just do
#    ln -s $(HOME)/src/contrib-protobufs $(HOME)/src/swipl-devel/packages/protobufs

.PHONY: rebuild rebuild_clean rebuild other_tests

rebuild_clean:  # TODO: rename as dist_clean
	cd ../../.. && git clean -dxf
	$(MAKE) rebuild

rebuild:
	cd ../../.. && \
		mkdir -p build && \
		cd build && \
		cmake -G Ninja .. && \
		ninja && \
		ctest -j8
	@# gio open $(HOME)/src/swipl-devel/build/packages/protobufs/protobufs.html

rebuild0: # same as rebuild but without the test
	cd ../../.. && \
		mkdir -p build && \
		cd build && \
		cmake -G Ninja .. && \
		ninja

# Generate the documentation from ../protobufs.pl
# The result is in ../doc/protobufs.html
docs:
	cd .. && $(SWIPL) -g 'use_module(library(doc_files))' \
		-g 'doc_save(.,[])' -g halt protobufs.pl

.PHONY: tar
tar: # TODO: remove this
	$(MAKE) clean
	$(MAKE) -C ../interop clean
	$(MAKE) -C ../demo clean
	cd ../../.. && tar --create --bzip2 --file ~/Downloads/contrib-protobufs-$$(date +%Y-%m-%d-%H-%M).tbz2 packages/protobufs
	-$(MAKE)
	-$(MAKE) -C ../demo
	-$(MAKE) -C ../interop
	$(MAKE) etags

.PHONY: etags
etags:	../TAGS
../TAGS: ../*.pl ./*.pl ../interop/*.pl
	etags -l prolog -o $@ ../*.pl ./*.pl ../interop/*.pl

.PHONY: tkdiff
tkdiff:
	git difftool --tool=tkdiff --no-prompt
