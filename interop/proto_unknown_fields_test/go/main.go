package main

import (
	"encoding/hex"
	"fmt"
	"log"
	"os"

	"google.golang.org/protobuf/encoding/prototext"
	"google.golang.org/protobuf/proto"
	"google.golang.org/protobuf/reflect/protoreflect"

	itemv1 "example.com/proto_unknown_test/gen/v1"
	itemv2 "example.com/proto_unknown_test/gen/v2"
)

func formatUnknownFields(m proto.Message) string {
	raw := m.ProtoReflect().GetUnknown()
	if len(raw) == 0 {
		return "  <none>\n"
	}

	var out string
	out += fmt.Sprintf("  raw_bytes (%dB): %s\n", len(raw), hex.EncodeToString(raw))

	b := raw
	for len(b) > 0 {
		num, typ, n := protoreflect.RawFields(b).ConsumeTag()
		if n < 0 {
			out += "  <malformed tag>\n"
			break
		}
		b = b[n:]

		var valDesc string
		switch typ {
		case protoreflect.VarintType:
			v, vn := protoreflect.RawFields(b).ConsumeVarint()
			if vn < 0 {
				valDesc = "<malformed varint>"
				b = nil
			} else {
				valDesc = fmt.Sprintf("varint=%d", v)
				b = b[vn:]
			}
		case protoreflect.Fixed32Type:
			v, vn := protoreflect.RawFields(b).ConsumeFixed32()
			if vn < 0 {
				valDesc = "<malformed fixed32>"
				b = nil
			} else {
				valDesc = fmt.Sprintf("fixed32=%d", v)
				b = b[vn:]
			}
		case protoreflect.Fixed64Type:
			v, vn := protoreflect.RawFields(b).ConsumeFixed64()
			if vn < 0 {
				valDesc = "<malformed fixed64>"
				b = nil
			} else {
				valDesc = fmt.Sprintf("fixed64=%d", v)
				b = b[vn:]
			}
		case protoreflect.BytesType:
			v, vn := protoreflect.RawFields(b).ConsumeBytes()
			if vn < 0 {
				valDesc = "<malformed bytes>"
				b = nil
			} else {
				valDesc = fmt.Sprintf("bytes_hex=%s (%q)", hex.EncodeToString(v), string(v))
				b = b[vn:]
			}
		default:
			valDesc = fmt.Sprintf("wire_type=%d", typ)
			b = nil
		}
		out += fmt.Sprintf("  field_number=%d %s\n", num, valDesc)
	}
	return out
}

func main() {
	if len(os.Args) < 2 {
		fmt.Fprintf(os.Stderr, "Usage: %s <wire_file_path>\n", os.Args[0])
		os.Exit(2)
	}
	wirePath := os.Args[1]

	// 1. Create message with the additional field and write to argv[1].
	v2Msg := &itemv2.Item{
		Id:       "SKU-42",
		Quantity: 3,
		Note:     "handle with care",
	}

	wireBytes, err := proto.Marshal(v2Msg)
	if err != nil {
		log.Fatalf("marshal v2: %v", err)
	}
	if err := os.WriteFile(wirePath, wireBytes, 0o644); err != nil {
		log.Fatalf("write %s: %v", wirePath, err)
	}

	// 2. Read back from argv[1] into the schema without that field.
	diskBytes, err := os.ReadFile(wirePath)
	if err != nil {
		log.Fatalf("read %s: %v", wirePath, err)
	}
	v1Msg := &itemv1.Item{}
	if err := proto.Unmarshal(diskBytes, v1Msg); err != nil {
		log.Fatalf("unmarshal v1: %v", err)
	}

	// 3. Print both in readable text format, plus unknown fields.
	opts := prototext.MarshalOptions{Multiline: true, Indent: "  "}
	fmt.Println("=== v2 Item (written) ===")
	fmt.Print(opts.Format(v2Msg))
	fmt.Printf("file: %s (%dB): %s\n", wirePath, len(wireBytes), hex.EncodeToString(wireBytes))

	fmt.Println("\n=== v1 Item (read back) ===")
	fmt.Print(opts.Format(v1Msg))
	fmt.Println("unknown_fields:")
	fmt.Print(formatUnknownFields(v1Msg))

	// 4. Re-serialize v1 -> file -> v2 to verify round-trip preservation.
	reEncoded, err := proto.Marshal(v1Msg)
	if err != nil {
		log.Fatalf("marshal v1: %v", err)
	}
	if err := os.WriteFile(wirePath, reEncoded, 0o644); err != nil {
		log.Fatalf("write roundtrip %s: %v", wirePath, err)
	}
	roundtripBytes, err := os.ReadFile(wirePath)
	if err != nil {
		log.Fatalf("read roundtrip %s: %v", wirePath, err)
	}

	v2Roundtrip := &itemv2.Item{}
	if err := proto.Unmarshal(roundtripBytes, v2Roundtrip); err != nil {
		log.Fatalf("unmarshal roundtrip: %v", err)
	}

	fmt.Println("\n=== v2 Item after v1 -> v2 round-trip ===")
	fmt.Print(opts.Format(v2Roundtrip))

	if v1Msg.GetId() != v2Msg.GetId() || v1Msg.GetQuantity() != v2Msg.GetQuantity() {
		log.Fatalf("known field mismatch")
	}
	if v2Roundtrip.GetNote() != v2Msg.GetNote() {
		log.Fatalf("unknown field not preserved: got %q want %q", v2Roundtrip.GetNote(), v2Msg.GetNote())
	}
}
