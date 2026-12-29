from __future__ import annotations

import importlib
from pathlib import Path
import subprocess
import sys
import tempfile

from google.protobuf import text_format
from google.protobuf.unknown_fields import UnknownFieldSet


def compile_protos(proto_root: Path, out_dir: Path) -> None:
    proto_files = sorted(str(p) for p in proto_root.rglob("*.proto"))
    cmd = [
        "protoc",
        f"--proto_path={proto_root}",
        f"--python_out={out_dir}",
        *proto_files,
    ]
    subprocess.run(cmd, check=True)


def format_unknown_fields(msg) -> str:
    unknowns = UnknownFieldSet(msg)
    if len(unknowns) == 0:
        return "<none>"
    lines: list[str] = []
    for field in unknowns:
        lines.append(
            f"field_number={field.field_number} wire_type={field.wire_type} data={field.data!r}"
        )
    return "\n  ".join(lines)


def main() -> None:
    if len(sys.argv) < 2:
        print(f"Usage: {sys.argv[0]} <wire_file_path>", file=sys.stderr)
        sys.exit(2)

    wire_path = Path(sys.argv[1])
    base_dir = Path(__file__).resolve().parent.parent
    proto_root = base_dir / "proto"

    with tempfile.TemporaryDirectory() as tmp:
        gen_dir = Path(tmp) / "gen"
        gen_dir.mkdir()
        compile_protos(proto_root, gen_dir)

        sys.path.insert(0, str(gen_dir))
        v2_pb2 = importlib.import_module("v2.item_pb2")
        v1_pb2 = importlib.import_module("v1.item_pb2")

        # 1. Create message with the additional field and write to argv[1].
        v2_msg = v2_pb2.Item(
            id="SKU-42",
            quantity=3,
            note="handle with care",
        )
        wire_bytes = v2_msg.SerializeToString()
        wire_path.write_bytes(wire_bytes)

        # 2. Read back from argv[1] into the schema without that field.
        disk_bytes = wire_path.read_bytes()
        v1_msg = v1_pb2.Item()
        v1_msg.ParseFromString(disk_bytes)

        # 3. Print both in a readable format, plus raw unknown fields.
        print("=== v2 Item (written) ===")
        print(text_format.MessageToString(v2_msg).strip())
        print(f"file: {wire_path} ({len(wire_bytes)}B): {wire_bytes.hex()}")

        print("\n=== v1 Item (read back) ===")
        print(text_format.MessageToString(v1_msg).strip())
        print("unknown_fields:")
        print(f"  {format_unknown_fields(v1_msg)}")

        # 4. Re-serialize v1 -> file -> v2 to verify round-trip preservation.
        re_encoded = v1_msg.SerializeToString()
        wire_path.write_bytes(re_encoded)
        v2_roundtrip = v2_pb2.Item()
        v2_roundtrip.ParseFromString(wire_path.read_bytes())

        print("\n=== v2 Item after v1 -> v2 round-trip ===")
        print(text_format.MessageToString(v2_roundtrip).strip())

        assert v1_msg.id == v2_msg.id
        assert v1_msg.quantity == v2_msg.quantity
        assert v2_roundtrip.note == v2_msg.note


if __name__ == "__main__":
    main()
