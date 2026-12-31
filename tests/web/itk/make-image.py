"""Write an artificial image, IMAGE.nii.gz: three balls of different size and
brightness in noise.  The same every time, and with the standard library only.

usage: make-image.py IMAGE.nii.gz
"""
import gzip
import struct
import sys

SIZE = 48, 44, 40
SPACING = 1.0, 1.0, 1.25
BALLS = (((16, 16, 18), 9, 900), ((34, 28, 24), 7, 700), ((14, 34, 30), 4, 800))

header = bytearray(352)
struct.pack_into("<i", header, 0, 348)
struct.pack_into("<8h", header, 40, 3, *SIZE, 1, 1, 1, 1)
struct.pack_into("<hh", header, 70, 4, 16)                 # 16-bit integers
struct.pack_into("<8f", header, 76, 1, *SPACING, 0, 0, 0, 0)
struct.pack_into("<fff", header, 108, 352, 1, 0)           # offset, scale
struct.pack_into("<b", header, 123, 2)                     # millimetres
struct.pack_into("<hh", header, 252, 1, 0)                 # position: qform
struct.pack_into("<4s", header, 344, b"n+1\0")

state = 12345
voxels = []
for z in range(SIZE[2]):
    for y in range(SIZE[1]):
        for x in range(SIZE[0]):
            value = 100
            for (a, b, c), radius, brightness in BALLS:
                if ((x - a)**2 + (y - b)**2
                        + ((z - c) * SPACING[2])**2 <= radius**2):
                    value = brightness
            state = (1103515245 * state + 12345) % 2**31
            voxels.append(value + (state >> 16) % 201 - 100)

with open(sys.argv[1], "wb") as raw, gzip.GzipFile(
        fileobj=raw, mode="wb", mtime=0, filename="") as output:
    output.write(header)
    output.write(struct.pack(f"<{len(voxels)}h", *voxels))
