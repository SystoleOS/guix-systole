"""Use VTK in Pyodide without drawing, and check the numbers it computes."""
import math

from vtkmodules.vtkCommonCore import vtkIdTypeArray, vtkVersion
from vtkmodules.vtkFiltersCore import vtkMassProperties, vtkTriangleFilter
from vtkmodules.vtkFiltersSources import vtkCubeSource, vtkSphereSource
from vtkmodules.vtkIOXML import vtkXMLPolyDataReader, vtkXMLPolyDataWriter

import vtkmodules.vtkInteractionStyle  # noqa: F401
import vtkmodules.vtkRenderingOpenGL2  # noqa: F401
import vtkmodules.vtkRenderingUI  # noqa: F401
from vtkmodules.vtkRenderingCore import vtkRenderWindow, vtkRenderWindowInteractor


def measure(source):
    triangles = vtkTriangleFilter()
    triangles.SetInputConnection(source.GetOutputPort())
    mass = vtkMassProperties()
    mass.SetInputConnection(triangles.GetOutputPort())
    mass.Update()
    return triangles.GetOutput(), mass.GetVolume(), mass.GetSurfaceArea()


assert vtkVersion.GetVTKVersion() == "9.6.2", vtkVersion.GetVTKVersion()

# A box of 2 x 3 x 4: volume 24, surface 2 (2*3 + 3*4 + 4*2) = 52.
cube = vtkCubeSource()
cube.SetXLength(2)
cube.SetYLength(3)
cube.SetZLength(4)
mesh, volume, area = measure(cube)
assert mesh.GetNumberOfPolys() == 12, mesh.GetNumberOfPolys()
assert math.isclose(volume, 24, rel_tol=1e-6), volume
assert math.isclose(area, 52, rel_tol=1e-6), area
print(f"box 2 x 3 x 4: {mesh.GetNumberOfPolys()} triangles, "
      f"volume {volume:.3f}, area {area:.3f}")

# A sphere of radius 1, from triangles: a little less than 4/3 pi.
sphere = vtkSphereSource()
sphere.SetRadius(1)
sphere.SetThetaResolution(100)
sphere.SetPhiResolution(100)
mesh, volume, _ = measure(sphere)
assert 0.995 < volume / (4 / 3 * math.pi) < 1, volume
print(f"sphere of radius 1: volume {volume:.3f} (exact {4 / 3 * math.pi:.3f})")

# A file, compressed with the zlib of VTK, written and read again.
writer = vtkXMLPolyDataWriter()
writer.SetFileName("/tmp/sphere.vtp")
writer.SetInputData(mesh)
assert writer.Write() == 1
reader = vtkXMLPolyDataReader()
reader.SetFileName("/tmp/sphere.vtp")
reader.Update()
assert reader.GetOutput().GetNumberOfPolys() == mesh.GetNumberOfPolys()

# Ids of 64 bits, as Slicer has them.
assert vtkIdTypeArray().GetDataTypeSize() == 8

# The classes that draw in a browser are chosen; nothing is drawn here.
window, interactor = vtkRenderWindow(), vtkRenderWindowInteractor()
assert window.GetClassName() == "vtkWebAssemblyOpenGLRenderWindow"
assert interactor.GetClassName() == "vtkWebAssemblyRenderWindowInteractor"
print("ok: file round trip, 64-bit ids, WebGL classes (nothing drawn)")
