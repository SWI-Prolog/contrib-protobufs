#!/usr/bin/bash -xe

# On Debian, requires having installed
# protobuf-compiler
# libprotobuf-java python3-protobuf libprotobuf-dev
# default-jdk

BASE=$(realpath $(dirname "$0"))
cd $BASE/py

python3 test_unknown_field.py /tmp/unknown_field.py.wire

echo ==============

cd $BASE/cpp
mkdir -p build

cmake -S . -B build
cmake --build build
./build/test_unknown_field /tmp/unknown_field.cpp.wire

echo ==============

cd $BASE/java

PROTOBUF_JAR="/usr/share/java/protobuf.jar"

mkdir -p gen build
protoc --proto_path=../proto --java_out=gen ../proto/v1/item.proto ../proto/v2/item.proto

javac -cp "$PROTOBUF_JAR:gen:." -d build TestUnknownField.java

java -cp "build:$PROTOBUF_JAR:gen:." TestUnknownField /tmp/unknown_field.java.wire

# echo ===============

# mkdir -p gen
# protoc --proto_path=proto --go_out=gen --go_opt=module=example.com/proto_unknown_test/gen proto/v2/item.proto proto/v1/item.proto
# go mod tidy
# go run .  /tmp/unknown_field.go.wire
