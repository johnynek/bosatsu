"""Bosatsu releases that `bosatsu.toolchain(version = ...)` can select.

Each entry pins the release's detached toolchain manifest by the SHA-256 the
release published beside it as `bosatsu-toolchain.json.sha256`. Every other
release artifact's digest comes from that verified manifest. The URLs only say
where to fetch the bytes. `C_DEPENDENCY_SHA256` pins the upstream C sources
that a runtime archive names.
"""

def _release_asset(version, asset):
    return "https://github.com/johnynek/bosatsu/releases/download/v{}/{}".format(version, asset)

def _release(version, manifest_sha256, core_asset, c_runtime_asset):
    return {
        "c_runtime_urls": [_release_asset(version, c_runtime_asset)],
        "compiler_urls": [_release_asset(version, "bosatsu.jar")],
        "core_urls": [_release_asset(version, core_asset)],
        "manifest_sha256": manifest_sha256,
        "manifest_urls": [_release_asset(version, "bosatsu-toolchain.json")],
    }

RELEASES = {
    "0.0.71": _release(
        "0.0.71",
        "d3db48e698519627ec4460af2a46ba920d10bda8399c8f27ee34d5f4d2367a5a",
        core_asset = "core_alpha-v9.0.2.bosatsu_lib",
        c_runtime_asset = "bosatsu-c-runtime-f36920d34dd32eeeabecb8774b6716b2a344b5e7.tar.gz",
    ),
}

# The upstream C sources a runtime archive's c_runtime/deps.json may select.
# deps.json names each source archive by its BLAKE3 digest, which Bazel's
# downloader cannot check, so this table gives the SHA-256 of the same bytes,
# keyed by dependency name and that BLAKE3 digest. Any runtime archive that
# selects these sources can use them, released or not; one that selects other
# bytes needs a new entry here first, and a new upstream version also needs
# its BUILD file in c_runtime/ updated. The download locations come from
# deps.json itself.
C_DEPENDENCY_SHA256 = {
    "bdwgc": {
        # gc-8.2.8.tar.gz
        "blake3:0ec0780a271850fa1640a4d97c4dd8185cddcfd1bfb2563dd8501382fb85f6a4": "7649020621cb26325e1fb5c8742590d92fb48ce5c259b502faf7d9fb5dabb160",
    },
    "libuv": {
        # libuv-v1.52.1.tar.gz
        "blake3:433979d1027ec72d546e1e4440e193a9d587f1378a8405299d6f219d23c215b7": "66d511b9e6e334c0e62279eb234fbfb2b3110b1479c09b95b44c7afca8cff9e7",
    },
}
