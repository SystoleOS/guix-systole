"""Pack a compiled extension module as a wheel for Pyodide.

usage: make-wheel.py EXTENSION PLATFORM-TAG OUTPUT-DIRECTORY
"""
import base64
import hashlib
import pathlib
import sys
import zipfile

NAME, VERSION = "guix_wasm_probe", "1.0"

extension, platform, output = sys.argv[1:]
tag = f"cp314-cp314-{platform}"
info = f"{NAME}-{VERSION}.dist-info"
files = {
    f"{NAME}.cpython-314-wasm32-emscripten.so": pathlib.Path(extension).read_bytes(),
    f"{info}/METADATA":
        f"Metadata-Version: 2.1\nName: {NAME}\nVersion: {VERSION}\n".encode(),
    f"{info}/WHEEL":
        f"Wheel-Version: 1.0\nRoot-Is-Purelib: false\nTag: {tag}\n".encode(),
}


def digest(data):
    encoded = base64.urlsafe_b64encode(hashlib.sha256(data).digest())
    return "sha256=" + encoded.rstrip(b"=").decode()


record = "".join(f"{name},{digest(data)},{len(data)}\n"
                 for name, data in files.items())
files[f"{info}/RECORD"] = (record + f"{info}/RECORD,,\n").encode()

wheel = pathlib.Path(output) / f"{NAME}-{VERSION}-{tag}.whl"
with zipfile.ZipFile(wheel, "w", zipfile.ZIP_DEFLATED) as archive:
    for name, data in files.items():
        archive.writestr(name, data)
print(wheel)
