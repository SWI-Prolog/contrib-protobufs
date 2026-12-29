#include <cassert>
#include <cstdint>
#include <fstream>
#include <iomanip>
#include <iostream>
#include <sstream>
#include <string>

#include <google/protobuf/text_format.h>
#include <google/protobuf/unknown_field_set.h>

#include "v1/item.pb.h"
#include "v2/item.pb.h"

namespace {

std::string HexEncode(const std::string& bytes) {
  std::ostringstream oss;
  oss << std::hex << std::setfill('0');
  for (unsigned char b : bytes) {
    oss << std::setw(2) << static_cast<unsigned int>(b);
  }
  return oss.str();
}

std::string FormatText(const google::protobuf::Message& msg) {
  std::string out;
  google::protobuf::TextFormat::PrintToString(msg, &out);
  while (!out.empty() && (out.back() == '\n' || out.back() == '\r')) {
    out.pop_back();
  }
  return out;
}

void WriteFile(const std::string& path, const std::string& data) {
  std::ofstream out(path, std::ios::binary | std::ios::trunc);
  if (!out) {
    std::cerr << "Failed to open file for writing: " << path << '\n';
    std::exit(1);
  }
  out.write(data.data(), static_cast<std::streamsize>(data.size()));
  if (!out) {
    std::cerr << "Failed to write file: " << path << '\n';
    std::exit(1);
  }
}

std::string ReadFile(const std::string& path) {
  std::ifstream in(path, std::ios::binary | std::ios::ate);
  if (!in) {
    std::cerr << "Failed to open file for reading: " << path << '\n';
    std::exit(1);
  }
  const auto size = in.tellg();
  std::string data(static_cast<std::size_t>(size), '\0');
  in.seekg(0);
  if (size > 0 && !in.read(data.data(), size)) {
    std::cerr << "Failed to read file: " << path << '\n';
    std::exit(1);
  }
  return data;
}

void PrintUnknownFields(const google::protobuf::Message& msg) {
  const auto& reflection = *msg.GetReflection();
  const auto& unknowns = reflection.GetUnknownFields(msg);

  if (unknowns.empty()) {
    std::cout << "  <none>\n";
    return;
  }

  for (int i = 0; i < unknowns.field_count(); ++i) {
    const auto& field = unknowns.field(i);
    std::cout << "  field_number=" << field.number()
              << " type=" << field.type();
    switch (field.type()) {
      case google::protobuf::UnknownField::TYPE_VARINT:
        std::cout << " varint=" << field.varint();
        break;
      case google::protobuf::UnknownField::TYPE_FIXED32:
        std::cout << " fixed32=" << field.fixed32();
        break;
      case google::protobuf::UnknownField::TYPE_FIXED64:
        std::cout << " fixed64=" << field.fixed64();
        break;
      case google::protobuf::UnknownField::TYPE_LENGTH_DELIMITED:
        std::cout << " bytes_hex=" << HexEncode(field.length_delimited());
        break;
      case google::protobuf::UnknownField::TYPE_GROUP:
        std::cout << " group_fields=" << field.group().field_count();
        break;
    }
    std::cout << '\n';
  }
}

}  // namespace

int main(int argc, char* argv[]) {
  if (argc < 2) {
    std::cerr << "Usage: " << argv[0] << " <wire_file_path>\n";
    return 2;
  }
  const std::string wire_path = argv[1];

  // 1. Create message with the additional field and write to argv[1].
  demo::v2::Item v2_msg;
  v2_msg.set_id("SKU-42");
  v2_msg.set_quantity(3);
  v2_msg.set_note("handle with care");

  std::string wire_bytes;
  assert(v2_msg.SerializeToString(&wire_bytes));
  WriteFile(wire_path, wire_bytes);

  // 2. Read back from argv[1] into the schema without that field.
  const std::string disk_bytes = ReadFile(wire_path);
  demo::v1::Item v1_msg;
  assert(v1_msg.ParseFromString(disk_bytes));

  // 3. Print both in readable text format, plus unknown fields.
  std::cout << "=== v2 Item (written) ===\n"
            << FormatText(v2_msg) << '\n'
            << "file: " << wire_path << " (" << wire_bytes.size()
            << "B): " << HexEncode(wire_bytes) << '\n';

  std::cout << "\n=== v1 Item (read back) ===\n"
            << FormatText(v1_msg) << '\n'
            << "unknown_fields:\n";
  PrintUnknownFields(v1_msg);

  // 4. Re-serialize v1 -> file -> v2 to verify round-trip preservation.
  std::string re_encoded;
  assert(v1_msg.SerializeToString(&re_encoded));
  WriteFile(wire_path, re_encoded);

  demo::v2::Item v2_roundtrip;
  assert(v2_roundtrip.ParseFromString(ReadFile(wire_path)));

  std::cout << "\n=== v2 Item after v1 -> v2 round-trip ===\n"
            << FormatText(v2_roundtrip) << '\n';

  assert(v1_msg.id() == v2_msg.id());
  assert(v1_msg.quantity() == v2_msg.quantity());
  assert(v2_roundtrip.note() == v2_msg.note());

  return 0;
}
