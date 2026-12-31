"""The scene of the demo: a hollow ball without one corner, coloured by height.

main.js calls the functions in `steps' one by one.
"""


def import_modules():
    global vtk
    import vtkmodules.vtkInteractionStyle  # noqa: F401
    import vtkmodules.vtkRenderingFreeType  # noqa: F401
    import vtkmodules.vtkRenderingOpenGL2  # noqa: F401
    import vtkmodules.vtkRenderingUI  # noqa: F401
    from types import SimpleNamespace
    from vtkmodules import (vtkCommonCore, vtkCommonDataModel, vtkFiltersCore,
                            vtkImagingHybrid, vtkInteractionStyle,
                            vtkRenderingCore)
    vtk = SimpleNamespace()
    for module in (vtkCommonCore, vtkCommonDataModel, vtkFiltersCore,
                   vtkImagingHybrid, vtkInteractionStyle, vtkRenderingCore):
        vars(vtk).update(vars(module))
    return "VTK " + vtk.vtkVersion.GetVTKVersion()


def compute_surface():
    global surface, colour, mass
    # A ball of radius 1 without a ball of radius 0.6 and without one corner.
    outer, inner, corner = vtk.vtkSphere(), vtk.vtkSphere(), vtk.vtkBox()
    outer.SetRadius(1)
    inner.SetRadius(0.6)
    corner.SetBounds(0, 2, 0, 2, 0, 2)
    solid = vtk.vtkImplicitBoolean()
    solid.SetOperationTypeToDifference()
    for function in outer, inner, corner:
        solid.AddFunction(function)

    sample = vtk.vtkSampleFunction()
    sample.SetImplicitFunction(solid)
    sample.SetModelBounds(-1.2, 1.2, -1.2, 1.2, -1.2, 1.2)
    sample.SetSampleDimensions(80, 80, 80)
    sample.ComputeNormalsOff()
    surface = vtk.vtkContourFilter()
    surface.SetInputConnection(sample.GetOutputPort())
    surface.SetValue(0, 0)
    colour = vtk.vtkElevationFilter()
    colour.SetInputConnection(surface.GetOutputPort())
    colour.SetLowPoint(0, -1, 0)
    colour.SetHighPoint(0, 1, 0)
    colour.Update()
    mass = vtk.vtkMassProperties()
    mass.SetInputConnection(surface.GetOutputPort())
    mass.Update()
    return summary()


def summary():
    return (f"{surface.GetOutput().GetNumberOfPolys()} triangles, "
            f"volume {mass.GetVolume():.3f}")


def create_window():
    global renderer, window
    mapper = vtk.vtkPolyDataMapper()
    mapper.SetInputConnection(colour.GetOutputPort())
    actor = vtk.vtkActor()
    actor.SetMapper(mapper)
    renderer = vtk.vtkRenderer()
    renderer.SetBackground(0.1, 0.15, 0.25)
    renderer.AddActor(actor)

    window = vtk.vtkRenderWindow()
    window.SetCanvasSelector("#view")
    window.SetMultiSamples(0)
    window.SetSize(800, 600)
    window.AddRenderer(renderer)
    return window.GetClassName()


def create_context():
    window.Initialize()
    # Without a context, any drawing would end Python.
    if not window.GetGenericDisplayId():
        raise RuntimeError("VTK got no WebGL 2 context for the canvas")


def start_interactor():
    global interactor
    interactor = vtk.vtkRenderWindowInteractor()
    interactor.SetCanvasSelector("#view")
    interactor.SetExpandCanvasToContainer(False)
    interactor.SetInstallHTMLResizeObserver(False)
    interactor.SetRenderWindow(window)
    interactor.SetInteractorStyle(vtk.vtkInteractorStyleTrackballCamera())
    interactor.Initialize()


def draw_ball():
    renderer.ResetCamera()
    renderer.GetActiveCamera().Azimuth(35)
    renderer.GetActiveCamera().Elevation(30)
    renderer.ResetCameraClippingRange()
    window.Render()


def draw_text():
    text = vtk.vtkTextActor()
    text.SetInput(f"VTK {vtk.vtkVersion.GetVTKVersion()} in Pyodide")
    text.GetTextProperty().SetFontSize(24)
    text.SetPosition(16, 16)
    renderer.AddViewProp(text)
    window.Render()


def process_events():
    interactor.ProcessEvents()


steps = [
    ["Import the VTK modules", import_modules],
    ["Compute the surface", compute_surface],
    ["Create the window", create_window],
    ["Create the WebGL context", create_context],
    ["Start the interactor", start_interactor],
    ["Draw the ball", draw_ball],
    ["Draw the text", draw_text],
]
