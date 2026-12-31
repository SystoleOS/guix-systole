"""Draw surfaces, lines and points in many ways, as the scene of the demo page.

With check-page.mjs this shows that the shaders that VTK makes for them pass on
no more values than a browser may allow, which is 8 vectors.  Colours of points
or cells, a texture and clipping planes at once are too many, so that is left out.
"""

from itertools import product

import vtkmodules.vtkInteractionStyle  # noqa: F401
import vtkmodules.vtkRenderingFreeType  # noqa: F401
import vtkmodules.vtkRenderingOpenGL2  # noqa: F401
import vtkmodules.vtkRenderingUI  # noqa: F401
from vtkmodules.vtkCommonDataModel import (vtkImageData, vtkMultiBlockDataSet,
                                           vtkPlane)
from vtkmodules.vtkCommonCore import vtkUnsignedCharArray
from vtkmodules.vtkFiltersSources import (vtkLineSource, vtkPlaneSource,
                                          vtkSphereSource)
from vtkmodules.vtkRenderingCore import (
    vtkActor, vtkCompositePolyDataMapper, vtkGlyph3DMapper,
    vtkHardwareSelector, vtkImageSlice, vtkImageSliceMapper, vtkPolyDataMapper,
    vtkRenderer, vtkRenderWindow, vtkTexture)

drawings = 0
window = vtkRenderWindow()
window.SetCanvasSelector("#view")
window.SetMultiSamples(0)
window.SetSize(800, 600)
window.Initialize()


def draw(prop, pick=False):
    global drawings
    renderer = vtkRenderer()
    renderer.AddViewProp(prop)
    window.AddRenderer(renderer)
    renderer.ResetCamera()
    window.Render()
    if pick:
        selector = vtkHardwareSelector()
        selector.SetRenderer(renderer)
        selector.SetArea(0, 0, 20, 20)
        selector.Select()
    window.RemoveRenderer(renderer)
    drawings += 1


def image():
    data = vtkImageData()
    data.SetDimensions(8, 8, 1)
    data.AllocateScalars(3, 3)  # unsigned char
    data.GetPointData().GetScalars().Fill(200)
    return data


def coloured(source, cells):
    source.Update()
    data = source.GetOutput()
    colours = vtkUnsignedCharArray()
    colours.SetNumberOfComponents(3)
    colours.SetNumberOfTuples(
        data.GetNumberOfCells() if cells else data.GetNumberOfPoints())
    colours.Fill(120)
    (data.GetCellData() if cells else data.GetPointData()).SetScalars(colours)
    return data


def clip(mapper, count=6):
    for i in range(count):
        plane = vtkPlane()
        plane.SetOrigin(0, 0, -5 - i)
        plane.SetNormal(0, 0, 1)
        mapper.AddClippingPlane(plane)


def actor_for(source, style, edges, texture, clipped, cells):
    mapper = vtkPolyDataMapper()
    mapper.SetInputData(coloured(source, cells))
    if clipped:
        clip(mapper)
        mapper.SetScalarVisibility(not texture)
    actor = vtkActor()
    actor.SetMapper(mapper)
    prop = actor.GetProperty()
    getattr(prop, f"SetRepresentationTo{style}")()
    prop.SetEdgeVisibility(edges)
    prop.SetLineWidth(5)
    prop.SetPointSize(9)
    prop.SetRenderLinesAsTubes(True)
    prop.SetRenderPointsAsSpheres(True)
    if texture:
        actor.SetTexture(vtkTexture())
        actor.GetTexture().SetInputData(image())
    return actor


def surfaces():
    for style, *options in product(("Surface", "Wireframe", "Points"),
                                   *[(False, True)] * 4):
        edges, texture, clipped, cells = options
        source = vtkPlaneSource() if texture else vtkSphereSource()
        draw(actor_for(source, style, edges, texture, clipped, cells), pick=True)


def lines():
    for clipped, cells in product((False, True), repeat=2):
        draw(actor_for(vtkLineSource(), "Surface", False, False, clipped, cells),
             pick=True)


def composite():
    blocks = vtkMultiBlockDataSet()
    for i in range(2):
        blocks.SetBlock(i, coloured(vtkSphereSource(), bool(i)))
    for clipped in False, True:
        mapper = vtkCompositePolyDataMapper()
        mapper.SetInputDataObject(blocks)
        if clipped:
            clip(mapper)
        actor = vtkActor()
        actor.SetMapper(mapper)
        actor.GetProperty().EdgeVisibilityOn()
        draw(actor, pick=True)


def glyphs():
    source = vtkSphereSource()
    mapper = vtkGlyph3DMapper()
    mapper.SetInputData(coloured(vtkSphereSource(), False))
    mapper.SetSourceConnection(source.GetOutputPort())
    actor = vtkActor()
    actor.SetMapper(mapper)
    draw(actor)


def slices():
    mapper = vtkImageSliceMapper()
    mapper.SetInputData(image())
    slice_ = vtkImageSlice()
    slice_.SetMapper(mapper)
    draw(slice_)


def summary():
    return f"{drawings} drawings"


def process_events():
    pass


steps = [["Draw surfaces", surfaces], ["Draw lines", lines],
         ["Draw composite data", composite], ["Draw glyphs", glyphs],
         ["Draw slices", slices]]
