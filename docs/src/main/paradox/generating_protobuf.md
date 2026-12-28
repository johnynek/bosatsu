# Generating Protobuf from Bosatsu Values

Use the `protoc-gen-bosatsu` plugin when a consumer expects a binary
protobuf message. You can take the same shop configuration used for
[JSON](generating_json.html#write-json) and [YAML](generating_json.html#write-yaml)
and [encode it as an `AppConfig`](#encode-a-message).

The plugin generates Bosatsu `struct`/`enum` models from `.proto` files and
also emits two codec functions for each message.

- `encode_<Message>: <Message> -> Bosatsu/Bytes::Bytes`
- `decode_<Message>: Bosatsu/Bytes::Bytes -> Option[<Message>]`

The generated packages export the message constructors, enum variants and
oneof cases. Import them to build messages and pattern match decoded values.

Type and constructor names use PascalCase. Nested names include their owner,
so the `text` case of `oneof body` in `Payload` becomes `PayloadBodyText`.
An enum value already prefixed with its enum name uses that prefix once,
so `Mode.MODE_ACTIVE` becomes `ModeActive`. When names collide in a package,
the generator adds a numeric suffix starting at `2`. Field names use snake case.

With Bazel, `bosatsu_protobuf` generates one Bosatsu package per logical
proto import path. For example, `demo/v1/user_profile.proto` becomes
`Proto/Demo/V1/UserProfile`. The standalone plugin below continues to use
the protobuf package name.

The generated codecs use `Bosatsu/Proto/Wire`, so they run in JVM eval, Python
transpile, and C transpile flows without linking protobuf runtime libraries in
those targets.

## Quick Start

Start in a [Bosatsu checkout](contribute.html#work-from-a-checkout)
on `main` with the protobuf compiler (`protoc`) on your path.
This example uses the compiler plugin and core library from that
checkout together.

Build the CLI assembly.

```bash
sbt cli/assembly
```

Run `protoc` with the Bosatsu plugin on the
[example schema](https://github.com/johnynek/bosatsu/blob/main/core/src/test/resources/protobuf/config_v1.proto).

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
to pick up the new byte conversions and fixed-width integer types.

Check the generated package against the local library sources.

```bash
./bosatsuj tool check \
  --input_all_subdir test_workspace \
  --input_all_subdir "$generated_dir"
```

## Encode a message

After the [quick start](#quick-start), keep the same shell open so
`generated_dir` still points to the generated package.
The checkout includes [the shop configuration](why_bosatsu.html#try-changing-a-rule)
and the following example in `docs/examples/config/`.

`ConfigExample` imports the shop's `production` record. The generated
`AppConfig` has more fields, so we give the unused fields their
proto3 defaults. The replica counts `1` and `3` both fit `uint32`.
For counts from an external source, check the range before converting.

@@snip [ConfigExample.bosatsu](../../../examples/config/ConfigExample.bosatsu) { type=bosatsu }

`payload` is the binary `Bytes` value to send to the consumer.
The test converts it to a list so you can see the individual bytes.
`10, 4` introduces field 1 and its four bytes of text, `shop`.
`16, 3` encodes field 2 and its value, three replicas.

Run the tests from the checkout root.

```sh
./bosatsuj tool test \
  --input_all_subdir test_workspace \
  --input_all_subdir "$generated_dir" \
  --input_dir docs/examples/config \
  --test_package ConfigExample
```

Both tests should pass. The first checks the bytes emitted by this
encoder. The second checks that decoding recovers the name and count.

## Numeric fields

The generated models and `Bosatsu/Proto/Wire` use `Bosatsu/Num/Int64` for
integer values, including enum numbers and raw numeric bits. Field numbers,
lengths and byte offsets still use `Int`.

| Protobuf type | Bosatsu type | Conversion |
|---|---|---|
| `int64`, `sint64`, `sfixed64` | `Int64` | Signed 64-bit value |
| `uint64`, `fixed64` | `Int64` | All 64 bits, including the sign bit |
| `int32`, `sint32`, `sfixed32`, enum numbers | `Int64` | Write the low 32 bits and sign-extend on read |
| `uint32`, `fixed32` | `Int64` | Write the low 32 bits and zero-extend on read |
| `float` | `Float64` | Round to binary32 on write and widen on read |
| `double` | `Float64` | Binary64 |

Use `int_to_Int64` for a checked signed conversion. For an unsigned 64-bit
quantity, check that the input is in range before using
`int_low_bits_to_Int64`. For example, the largest `uint64` has the same bits
as signed `-1`. Mask the signed result to recover the unsigned magnitude.

```bosatsu
from Bosatsu/Num/Int64 import int_low_bits_to_Int64, int64_to_Int
from Bosatsu/Proto/Wire import encode_varint_u64, decode_packed_varints

maximum = 18446744073709551615
encoded = encode_varint_u64(int_low_bits_to_Int64(maximum))
test = Assertion(
  match decode_packed_varints(encoded):
    case Some([bits]): eq_Int(and_Int(int64_to_Int(bits), maximum), maximum)
    else: False,
  "uint64 maximum"
)
```

A varint can occupy at most ten bytes. If there is a tenth byte, it must
be `0x00` or `0x01`. Both packed and ordinary field decoders return `None`
on overflow or truncation. Repeated numeric fields accept packed and
unpacked records in input order, regardless of the schema's write setting.

## Notes

- Phase 1 supports `proto3` only.
- Unknown fields are skipped while decoding.
- Map fields are represented as `List[(K, V)]` in generated Bosatsu.
