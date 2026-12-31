import pathlib
import site
import sys

directory = pathlib.Path(site.getsitepackages()[0], "slicer_deps")
sys.path.insert(0, str(directory))

import numpy  # noqa: E402
import slicer_deps_probe  # noqa: E402


def expect(name, expected, *arguments):
    result = slicer_deps_probe.run(name, *arguments)
    if result != expected:
        raise AssertionError(f"{name}: {result}, expected {expected}")
    print(f"ok: {name}: {result}")


expect("teem", "3x2 sum 21.5")
expect("libarchive", "scene/scene.mrml 10000")
expect("json", "markups 4")
expect("module", "Scale 2 parameters, result 18",
       (directory / "Scale.xml").read_text())
expect("vtkAddon", "matrix 7")

# The Python module of vtkAddon, wrapped like those of Slicer, together with
# the modules of VTK and with NumPy.
import vtkAddonPython  # noqa: E402
from vtkmodules.util.numpy_support import vtk_to_numpy  # noqa: E402
from vtkmodules.vtkCommonCore import vtkPoints  # noqa: E402

points, curve = vtkPoints(), vtkAddonPython.vtkCurveGenerator()
for x in range(4):
    points.InsertNextPoint(x, 0, 0)
curve.SetInputPoints(points)
curve.SetCurveTypeToLinearSpline()
curve.SetNumberOfPointsPerInterpolatingSegment(5)
curve.Update()
x = vtk_to_numpy(curve.GetOutputPoints().GetData())[:, 0]
if len(x) != 16 or not numpy.allclose(numpy.diff(x), 0.2):
    raise AssertionError(f"vtkCurveGenerator: {x}")
print(f"ok: vtkAddon in Python, NumPy {numpy.__version__}: {len(x)} points")
