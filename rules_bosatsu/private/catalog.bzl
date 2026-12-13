"""Bosatsu releases that `bosatsu.toolchain(version = ...)` can select.

Each entry pins the release's detached toolchain manifest by the SHA-256 the
release published beside it as `bosatsu-toolchain.json.sha256`. Every other
artifact digest comes from that verified manifest. The URLs only say where to
fetch the bytes.
"""

def _release_asset(version, asset):
    return "https://github.com/johnynek/bosatsu/releases/download/v{}/{}".format(version, asset)

def _release(version, manifest_sha256, core_asset):
    return {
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
    ),
}
