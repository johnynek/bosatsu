"""Reads pins from a version 1 Bosatsu toolchain manifest.

Starlark reads only what it needs before running anything: the schema version,
the compiler jar's SHA-256, the core library's identity and SHA-256 and the C
runtime archive's SHA-256. Once
the jar matches its pin, the compiler repository runs the jar's own
`tool verify-toolchain` on the manifest, so the full schema is checked by the
same reader that later stages use.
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

def _decode(content, source):
    manifest = json.decode(content, default = None)
    if type(manifest) != "dict":
        _invalid(source, "expected a JSON object")
    version = manifest.get("schema_version")
    if type(version) != "int" or version != 1:
        _invalid(source, "unsupported schema_version {}, expected 1".format(repr(version)))
    return manifest

def _digest(manifest, component, source):
    entry = manifest.get(component)
    digest = entry.get("sha256") if type(entry) == "dict" else None
    if not is_sha256_hex(digest):
        _invalid(source, "{}.sha256 must be 64 lowercase hexadecimal digits, got {}".format(component, repr(digest)))
    return digest

def manifest_core(content, source):
    """Returns the core library's `name`, `version` and `sha256` from a version 1 manifest.

    Args:
      content: the manifest text, already authenticated by its SHA-256.
      source: where the bytes came from, for diagnostics.

    Returns:
      A dict with the core library's name, version and SHA-256.
    """
    manifest = _decode(content, source)
    sha256 = _digest(manifest, "core", source)
    core = manifest["core"]
    for field in ("library_name", "version"):
        if type(core.get(field)) != "string" or not core[field]:
            _invalid(source, "core.{} must be a nonempty string".format(field))
    return {"name": core["library_name"], "sha256": sha256, "version": core["version"]}

def manifest_compiler_sha256(content, source):
    """Returns the compiler jar's SHA-256 from a version 1 manifest.

    Args:
      content: the manifest text, already authenticated by its SHA-256.
      source: where the bytes came from, for diagnostics.

    Returns:
      The `compiler.sha256` digest.
    """
    return _digest(_decode(content, source), "compiler", source)

def manifest_c_runtime_sha256(content, source):
    """Returns the C runtime archive's SHA-256 from a version 1 manifest.

    Args:
      content: the manifest text, already authenticated by its SHA-256.
      source: where the bytes came from, for diagnostics.

    Returns:
      The `c_runtime.sha256` digest.
    """
    return _digest(_decode(content, source), "c_runtime", source)
