"""The scene of the demo: an artificial image that ITK reads, compares with
native ITK and smooths; VTK draws the surface at the threshold that ITK found.

main.js calls the functions in `steps' one by one.
"""


def import_modules():
    global vtk, itk_check
    import vtkmodules.vtkInteractionStyle  # noqa: F401
    import vtkmodules.vtkRenderingFreeType  # noqa: F401
    import vtkmodules.vtkRenderingOpenGL2  # noqa: F401
    import vtkmodules.vtkRenderingUI  # noqa: F401
    from types import SimpleNamespace
    from vtkmodules import (vtkCommonCore, vtkCommonDataModel, vtkFiltersCore,
                            vtkFiltersModeling, vtkInteractionStyle,
                            vtkRenderingCore)
    import itk_check
    vtk = SimpleNamespace()
    for module in (vtkCommonCore, vtkCommonDataModel, vtkFiltersCore,
                   vtkFiltersModeling, vtkInteractionStyle, vtkRenderingCore):
        vars(vtk).update(vars(module))
    return "VTK " + vtk.vtkVersion.GetVTKVersion()


def filter_image():
    global image, voxels, threshold, objects
    # Raises an error if the numbers are not those of native ITK.
    text, size, spacing, voxels = itk_check.run()
    print(text)
    numbers = {name: values for name, *values in map(str.split, text.splitlines())}
    threshold, objects = float(numbers["otsu"][0]), len(numbers["objects"])

    # The array uses the memory of `voxels', which must stay.
    array = vtk.vtkFloatArray()
    array.SetVoidArray(voxels, len(voxels) // 4, 1)
    image = vtk.vtkImageData()
    image.SetDimensions(size)
    image.SetSpacing(spacing)
    image.GetPointData().SetScalars(array)
    return "the numbers are those of native ITK"


def compute_surface():
    global surface, colour, outline
    surface = vtk.vtkFlyingEdges3D()
    surface.SetInputData(image)
    surface.SetValue(0, threshold)
    colour = vtk.vtkElevationFilter()
    colour.SetInputConnection(surface.GetOutputPort())
    bounds = image.GetBounds()
    colour.SetLowPoint(0, bounds[2], 0)
    colour.SetHighPoint(0, bounds[3], 0)
    colour.Update()
    outline = vtk.vtkOutlineFilter()
    outline.SetInputData(image)
    return summary()


def summary():
    return (f"ITK found {objects} objects, "
            f"{surface.GetOutput().GetNumberOfPolys()} triangles")


def create_window():
    global renderer, window
    renderer = vtk.vtkRenderer()
    renderer.SetBackground(0.1, 0.15, 0.25)
    for source in colour, outline:
        mapper = vtk.vtkPolyDataMapper()
        mapper.SetInputConnection(source.GetOutputPort())
        actor = vtk.vtkActor()
        actor.SetMapper(mapper)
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


def draw_balls():
    renderer.ResetCamera()
    renderer.GetActiveCamera().Azimuth(35)
    renderer.GetActiveCamera().Elevation(30)
    renderer.ResetCameraClippingRange()
    window.Render()


def draw_text():
    text = vtk.vtkTextActor()
    text.SetInput(f"Filtered by ITK, drawn by VTK: {objects} objects")
    text.GetTextProperty().SetFontSize(24)
    text.SetPosition(16, 16)
    renderer.AddViewProp(text)
    window.Render()


def process_events():
    interactor.ProcessEvents()


steps = [
    ["Import the modules", import_modules],
    ["Read and filter the image with ITK", filter_image],
    ["Compute the surface", compute_surface],
    ["Create the window", create_window],
    ["Create the WebGL context", create_context],
    ["Start the interactor", start_interactor],
    ["Draw the balls", draw_balls],
    ["Draw the text", draw_text],
]
