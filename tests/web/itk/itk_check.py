"""Filter the image of this wheel with ITK and compare with the numbers that
the same filters gave on the computer that made the wheel."""
import math
import pathlib

import itk_probe

DATA = pathlib.Path(__file__).with_name("itk_check_data")
TOLERANCE = 1e-5  # relative; the voxels are 32-bit floats


def run():
    """Return the numbers as text and the smoothed image, or raise an error if
    the numbers differ."""
    text, size, spacing, voxels = itk_probe.filter_image(
        str(DATA / "image.nii.gz"))
    compare(text, (DATA / "native.txt").read_text())
    return text, size, spacing, voxels


def compare(text, native):
    lines, native_lines = text.splitlines(), native.splitlines()
    if len(lines) != len(native_lines) or not lines:
        raise AssertionError(f"different lines:\n{text}\nnative:\n{native}")
    for line, native_line in zip(lines, native_lines):
        (name, *values), (native_name, *native_values) = (
            line.split(), native_line.split())
        if (name != native_name or len(values) != len(native_values)
                or not all(math.isclose(float(a), float(b), rel_tol=TOLERANCE)
                           for a, b in zip(values, native_values))):
            raise AssertionError(f"ITK differs: {line}; native: {native_line}")


def test_missing_file():
    """An exception that ITK throws in one library arrives in another."""
    try:
        itk_probe.filter_image("/no/such/image.nii.gz")
    except RuntimeError as error:
        if "image.nii.gz" not in str(error):
            raise
    else:
        raise AssertionError("no error for a missing file")
