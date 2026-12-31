"""The scene of the demo: a hollow ball without one corner, coloured by height."""
from vtkmodules.vtkCommonCore import vtkVersion
from vtkmodules.vtkCommonDataModel import (vtkBox, vtkImplicitBoolean,
                                           vtkSphere)
from vtkmodules.vtkFiltersCore import (vtkContourFilter, vtkElevationFilter,
                                       vtkMassProperties)
from vtkmodules.vtkImagingHybrid import vtkSampleFunction
from vtkmodules.vtkInteractionStyle import vtkInteractorStyleTrackballCamera
from vtkmodules.vtkRenderingCore import (vtkActor, vtkPolyDataMapper,
                                         vtkRenderer, vtkRenderWindow,
                                         vtkRenderWindowInteractor,
                                         vtkTextActor)
import vtkmodules.vtkRenderingFreeType  # noqa: F401
import vtkmodules.vtkRenderingOpenGL2  # noqa: F401
import vtkmodules.vtkRenderingUI  # noqa: F401

# A ball of radius 1 without a ball of radius 0.6 and without one corner.
outer, inner, corner = vtkSphere(), vtkSphere(), vtkBox()
outer.SetRadius(1)
inner.SetRadius(0.6)
corner.SetBounds(0, 2, 0, 2, 0, 2)
solid = vtkImplicitBoolean()
solid.SetOperationTypeToDifference()
for function in outer, inner, corner:
    solid.AddFunction(function)

sample = vtkSampleFunction()
sample.SetImplicitFunction(solid)
sample.SetModelBounds(-1.2, 1.2, -1.2, 1.2, -1.2, 1.2)
sample.SetSampleDimensions(80, 80, 80)
sample.ComputeNormalsOff()
surface = vtkContourFilter()
surface.SetInputConnection(sample.GetOutputPort())
surface.SetValue(0, 0)
colour = vtkElevationFilter()
colour.SetInputConnection(surface.GetOutputPort())
colour.SetLowPoint(0, -1, 0)
colour.SetHighPoint(0, 1, 0)
mass = vtkMassProperties()
mass.SetInputConnection(surface.GetOutputPort())
mass.Update()

mapper = vtkPolyDataMapper()
mapper.SetInputConnection(colour.GetOutputPort())
actor = vtkActor()
actor.SetMapper(mapper)

text = vtkTextActor()
text.SetInput(f"VTK {vtkVersion.GetVTKVersion()} in Pyodide")
text.GetTextProperty().SetFontSize(24)
text.SetPosition(16, 16)

renderer = vtkRenderer()
renderer.SetBackground(0.1, 0.15, 0.25)
renderer.AddActor(actor)
renderer.AddViewProp(text)

window = vtkRenderWindow()
window.SetCanvasSelector("#view")
window.SetMultiSamples(0)
window.SetSize(800, 600)
window.AddRenderer(renderer)

interactor = vtkRenderWindowInteractor()
interactor.SetCanvasSelector("#view")
interactor.SetExpandCanvasToContainer(False)
interactor.SetInstallHTMLResizeObserver(False)
interactor.SetRenderWindow(window)
interactor.SetInteractorStyle(vtkInteractorStyleTrackballCamera())

renderer.ResetCamera()
renderer.GetActiveCamera().Azimuth(35)
renderer.GetActiveCamera().Elevation(30)
renderer.ResetCameraClippingRange()
interactor.Initialize()
window.Render()

summary = (f"{surface.GetOutput().GetNumberOfPolys()} triangles, "
           f"volume {mass.GetVolume():.3f}")
