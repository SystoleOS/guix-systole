"""Pack directories and files as a wheel for Pyodide.

usage: make-wheel.py --name NAME --version VERSION --license SPDX
                     --summary TEXT --platform TAG --output DIRECTORY
                     SOURCE=PREFIX...

SOURCE is a file or a directory; its files are put below PREFIX in the wheel.
A PREFIX that starts with "licenses" goes to the metadata directory.  The same
input gives the same wheel: files are sorted and have a fixed time.
"""
import argparse
import base64
import hashlib
import pathlib
import zipfile

parser = argparse.ArgumentParser()
for option in ("name", "version", "license", "summary", "platform", "output"):
    parser.add_argument(f"--{option}", required=True)
parser.add_argument("contents", nargs="+")
args = parser.parse_args()

tag = f"cp314-cp314-{args.platform}"
stem = f"{args.name.replace('-', '_')}-{args.version}"
info = f"{stem}.dist-info"

files = {}
for item in args.contents:
    source, prefix = item.rsplit("=", 1)
    source = pathlib.Path(source)
    if prefix.startswith("licenses"):
        prefix = f"{info}/{prefix}"
    prefix = pathlib.PurePosixPath(prefix)
    if source.is_dir():
        for path in source.rglob("*"):
            if path.is_file() and "__pycache__" not in path.parts:
                files[str(prefix / path.relative_to(source))] = path
    else:
        files[str(prefix / source.name)] = source

license_files = [name.removeprefix(f"{info}/licenses/")
                 for name in sorted(files) if name.startswith(f"{info}/licenses/")]
metadata = {
    f"{info}/METADATA": "\n".join([
        "Metadata-Version: 2.4",
        f"Name: {args.name}",
        f"Version: {args.version}",
        f"Summary: {args.summary}",
        f"License-Expression: {args.license}",
        *(f"License-File: {name}" for name in license_files), ""]),
    f"{info}/WHEEL": "\n".join([
        "Wheel-Version: 1.0", "Generator: guix-systole",
        "Root-Is-Purelib: false", f"Tag: {tag}", ""]),
}

record = []
wheel = pathlib.Path(args.output) / f"{stem}-{tag}.whl"
wheel.parent.mkdir(parents=True, exist_ok=True)
with zipfile.ZipFile(wheel, "w") as archive:
    def add(name, data):
        entry = zipfile.ZipInfo(name, (1980, 1, 1, 0, 0, 0))
        entry.external_attr = 0o644 << 16
        entry.compress_type = zipfile.ZIP_DEFLATED
        archive.writestr(entry, data, compresslevel=9)

    for name, data in sorted({**files, **metadata}.items()):
        data = data.encode() if isinstance(data, str) else data.read_bytes()
        add(name, data)
        digest = base64.urlsafe_b64encode(hashlib.sha256(data).digest())
        record.append(f"{name},sha256={digest.rstrip(b'=').decode()},{len(data)}")
    add(f"{info}/RECORD", "\n".join([*record, f"{info}/RECORD,,", ""]))
print(wheel, len(files), "files", wheel.stat().st_size, "bytes")
