#include <cassert>
#include <cstdint>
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

int main() {
  // 1. Create message with the additional field.
  demo::v2::Item v2_msg;
  v2_msg.set_id("SKU-42");
  v2_msg.set_quantity(3);
  v2_msg.set_note("handle with care");

  std::string wire_bytes;
  assert(v2_msg.SerializeToString(&wire_bytes));

  // 2. Parse into the schema without that field.
  demo::v1::Item v1_msg;
  assert(v1_msg.ParseFromString(wire_bytes));

  // 3. Print both in readable text format, plus unknown fields.
  std::cout << "=== v2 Item (written) ===\n"
            << FormatText(v2_msg) << '\n'
            << "wire_bytes (" << wire_bytes.size() << "B): " << HexEncode(wire_bytes) << '\n';

  std::cout << "\n=== v1 Item (read back) ===\n"
            << FormatText(v1_msg) << '\n'
            << "unknown_fields:\n";
  PrintUnknownFields(v1_msg);

  // 4. Verify round-trip preservation on re-serialization.
  std::string re_encoded;
  assert(v1_msg.SerializeToString(&re_encoded));

  demo::v2::Item v2_roundtrip;
  assert(v2_roundtrip.ParseFromString(re_encoded));

  std::cout << "\n=== v2 Item after v1 -> v2 round-trip ===\n"
            << FormatText(v2_roundtrip) << '\n';

  assert(v1_msg.id() == v2_msg.id());
  assert(v1_msg.quantity() == v2_msg.quantity());
  assert(v2_roundtrip.note() == v2_msg.note());

  return 0;
}
