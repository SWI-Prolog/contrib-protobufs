import com.google.protobuf.ByteString;
import com.google.protobuf.Message;
import com.google.protobuf.TextFormat;
import com.google.protobuf.UnknownFieldSet;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.HexFormat;
import java.util.List;
import java.util.Map;

public class TestUnknownField {

  private static String toHex(byte[] bytes) {
    return HexFormat.of().formatHex(bytes);
  }

  private static void printUnknownFields(Message msg) {
    UnknownFieldSet unknowns = msg.getUnknownFields();
    if (unknowns.asMap().isEmpty()) {
      System.out.println("  <none>");
      return;
    }

    for (Map.Entry<Integer, UnknownFieldSet.Field> entry : unknowns.asMap().entrySet()) {
      int fieldNumber = entry.getKey();
      UnknownFieldSet.Field field = entry.getValue();

      for (long v : field.getVarintList()) {
        System.out.printf("  field_number=%d type=VARINT value=%d%n", fieldNumber, v);
      }
      for (int v : field.getFixed32List()) {
        System.out.printf("  field_number=%d type=FIXED32 value=%d%n", fieldNumber, v);
      }
      for (long v : field.getFixed64List()) {
        System.out.printf("  field_number=%d type=FIXED64 value=%d%n", fieldNumber, v);
      }
      List<ByteString> blobs = field.getLengthDelimitedList();
      for (ByteString bs : blobs) {
        System.out.printf(
            "  field_number=%d type=LENGTH_DELIMITED bytes_hex=%s (%s)%n",
            fieldNumber, toHex(bs.toByteArray()), bs.toStringUtf8());
      }
      for (UnknownFieldSet group : field.getGroupList()) {
        System.out.printf(
            "  field_number=%d type=GROUP fields=%d%n", fieldNumber, group.asMap().size());
      }
    }
  }

  public static void main(String[] args) throws Exception {
    if (args.length < 1) {
      System.err.println("Usage: java TestUnknownField <wire_file_path>");
      System.exit(2);
    }
    Path wirePath = Path.of(args[0]);

    // 1. Create message with the additional field and write to args[0].
    demo.v2.ItemProto.Item v2Msg =
        demo.v2.ItemProto.Item.newBuilder()
            .setId("SKU-42")
            .setQuantity(3)
            .setNote("handle with care")
            .build();

    byte[] wireBytes = v2Msg.toByteArray();
    Files.write(wirePath, wireBytes);

    // 2. Read back from args[0] into the schema without that field.
    byte[] diskBytes = Files.readAllBytes(wirePath);
    demo.v1.ItemProto.Item v1Msg = demo.v1.ItemProto.Item.parseFrom(diskBytes);

    // 3. Print both in readable text format, plus unknown fields.
    System.out.println("=== v2 Item (written) ===");
    System.out.print(TextFormat.printer().printToString(v2Msg));
    System.out.printf("file: %s (%dB): %s%n", wirePath, wireBytes.length, toHex(wireBytes));

    System.out.println("\n=== v1 Item (read back) ===");
    System.out.print(TextFormat.printer().printToString(v1Msg));
    System.out.println("unknown_fields:");
    printUnknownFields(v1Msg);

    // 4. Re-serialize v1 -> file -> v2 to verify round-trip preservation.
    byte[] reEncoded = v1Msg.toByteArray();
    Files.write(wirePath, reEncoded);
    demo.v2.ItemProto.Item v2Roundtrip =
        demo.v2.ItemProto.Item.parseFrom(Files.readAllBytes(wirePath));

    System.out.println("\n=== v2 Item after v1 -> v2 round-trip ===");
    System.out.print(TextFormat.printer().printToString(v2Roundtrip));

    if (!v1Msg.getId().equals(v2Msg.getId()) || v1Msg.getQuantity() != v2Msg.getQuantity()) {
      throw new AssertionError("Known field mismatch");
    }
    if (!v2Roundtrip.getNote().equals(v2Msg.getNote())) {
      throw new AssertionError("Unknown field not preserved across v1 -> v2 round-trip");
    }
  }
}
