"""Draw twice although the browser refuses the shaders, as the scene of the demo
page.  The second attempt used to end Python.
"""

import vtkmodules.vtkRenderingOpenGL2  # noqa: F401
import vtkmodules.vtkRenderingUI  # noqa: F401
from vtkmodules.vtkFiltersSources import vtkSphereSource
from vtkmodules.vtkRenderingCore import (vtkActor, vtkPolyDataMapper,
                                         vtkRenderer, vtkRenderWindow)

attempts = 0


def attempt():
    global attempts
    source = vtkSphereSource()
    mapper = vtkPolyDataMapper()
    mapper.SetInputConnection(source.GetOutputPort())
    actor = vtkActor()
    actor.SetMapper(mapper)
    renderer = vtkRenderer()
    renderer.AddActor(actor)
    window = vtkRenderWindow()
    window.SetCanvasSelector("#view")
    window.AddRenderer(renderer)
    for _ in range(2):
        mapper.Modified()
        window.Render()
        attempts += 1


def summary():
    return f"{attempts} attempts"


def process_events():
    pass


# Not named "Draw...", because the page stops when a drawing is refused.
steps = [["Attempt to draw", attempt]]
