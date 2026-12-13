"""Reads the compiler pin from a version 1 Bosatsu toolchain manifest.

Starlark reads only what it needs before running anything: the schema version
and the compiler jar's SHA-256. Once the jar matches that pin, the compiler
repository runs the jar's own `tool verify-toolchain` on the manifest, so the
full schema is checked by the same reader that later stages use.
"""

_HEX_DIGITS = "0123456789abcdef"

def is_sha256_hex(value):
    """Whether value is a bare lowercase SHA-256 hex digest."""
    if type(value) != "string" or len(value) != 64:
        return False
    for digit in value.elems():
        if digit not in _HEX_DIGITS:
            return False
    return True

def check_sha256(value, what):
    """Returns value if it is a bare lowercase SHA-256 hex digest, else fails."""
    if is_sha256_hex(value):
        return value
    hint = ""
    if type(value) == "string" and value.startswith("sha256:"):
        hint = " (drop the sha256: prefix)"
    fail("{} must be 64 lowercase hexadecimal digits, got {}{}".format(what, repr(value), hint))

def _invalid(source, message):
    fail("invalid toolchain manifest {}: {}".format(source, message))

def manifest_compiler_sha256(content, source):
    """Returns the compiler jar's SHA-256 from a version 1 manifest.

    Args:
      content: the manifest text, already authenticated by its SHA-256.
      source: where the bytes came from, for diagnostics.

    Returns:
      The `compiler.sha256` digest.
    """
    manifest = json.decode(content, default = None)
    if type(manifest) != "dict":
        _invalid(source, "expected a JSON object")
    version = manifest.get("schema_version")
    if type(version) != "int" or version != 1:
        _invalid(source, "unsupported schema_version {}, expected 1".format(repr(version)))
    compiler = manifest.get("compiler")
    digest = compiler.get("sha256") if type(compiler) == "dict" else None
    if not is_sha256_hex(digest):
        _invalid(source, "compiler.sha256 must be 64 lowercase hexadecimal digits, got {}".format(repr(digest)))
    return digest
