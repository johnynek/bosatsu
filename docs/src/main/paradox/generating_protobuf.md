# Generating Protobuf from Bosatsu Values

The `protoc-gen-bosatsu` plugin generates protobuf codecs for Bosatsu.

The plugin generates Bosatsu `struct`/`enum` models from `.proto` files and
also emits two codec functions for each message.

- `encode_<Message>: <Message> -> Bosatsu/Bytes::Bytes`
- `decode_<Message>: Bosatsu/Bytes::Bytes -> Option[<Message>]`

The generated codecs use `Bosatsu/Proto/Wire`, so they run in JVM eval, Python
transpile, and C transpile flows without linking protobuf runtime libraries in
those targets.

## Quick Start

1. Build the CLI assembly.

```bash
sbt cli/assembly
```

2. Run `protoc` with the Bosatsu plugin.

```bash
generated_dir="$(mktemp -d)"
protoc \
  --plugin=protoc-gen-bosatsu=./protoc-gen-bosatsu \
  --bosatsu_out="$generated_dir" \
  --proto_path=. \
  core/src/test/resources/protobuf/config_v1.proto
```

The wrapper runs `./bosatsuj tool protoc-plugin`. The Node CLI also supports
`./bosatsu_node tool protoc-plugin`. The protobuf package `config.v1` becomes
`Proto/Config/V1`. Regenerate existing clients when upgrading to core_alpha 10
so their imports refer to `Bosatsu/Bytes` and the new UTF-8 conversions.

3. Check the generated package against the local library sources.

```bash
./bosatsuj tool check \
  --input_all_subdir test_workspace \
  --input_all_subdir "$generated_dir"
```

4. Decode a message and verify the encoding of its nonzero `replicas` field.
   The first byte encodes field 2 with wire type 0. The second is its value.

```bosatsu
package ConfigExample

from Bosatsu/Bytes import int_List_to_Bytes, bytes_to_Int_List
from Proto/Config/V1 import encode_AppConfig, decode_AppConfig

payload = int_List_to_Bytes([16, 3])
roundtrip_ok = match decode_AppConfig(payload):
  case Some(value): bytes_to_Int_List(encode_AppConfig(value)) matches [16, 3]
  case None: False

test = Assertion(roundtrip_ok, "replicas round trip")
```

## Notes

- Phase 1 supports `proto3` only.
- Unknown fields are skipped while decoding.
- Map fields are represented as `List[(K, V)]` in generated Bosatsu.
- Both protobuf `float` and `double` map to Bosatsu `Float64` in generated APIs.
