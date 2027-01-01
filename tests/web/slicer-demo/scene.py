"""The scene of the demo: Slicer shows an artificial image in three slice views
and a 3D view, with a segmentation by threshold and a point to drag.

main.js calls the functions in `steps' one by one.
"""
WIDTH, HEIGHT = 1000, 800
# Name of the view in Slicer, and its place on the canvas: column and row.
VIEWS = {"Red": (0, 0), "1": (1, 0), "Green": (0, 1), "Yellow": (1, 1)}
# The balls: centre (R, A, S) and radius in mm, all inside a cube of 120 mm.
BALLS = [((-25, 15, 0), 22), ((28, 20, 10), 15), ((5, -28, -8), 18)]


def start_slicer():
    global app, slicer, np
    import js
    import numpy as np
    import slicerweb
    app = slicerweb.initialize({
        "layout": "FourUp", "devicePixelRatio": js.devicePixelRatio,
        "screenWidth": js.screen.width, "screenHeight": js.screen.height})
    import slicer
    return (f"Slicer {app.applicationVersion}, "
            f"{len(app.moduleManager().modulesNames())} modules")


def make_image():
    global volume
    axis = np.arange(-60, 61, 1.5)
    s, a, r = np.meshgrid(axis, axis, axis, indexing="ij")
    values = np.random.default_rng(1).normal(40, 6, r.shape)
    for (x, y, z), radius in BALLS:
        distance = np.sqrt((r - x)**2 + (a - y)**2 + (s - z)**2)
        values += 160 * np.clip((radius - distance) / 3 + 0.5, 0, 1)
    to_ras = np.diag([1.5, 1.5, 1.5, 1])
    to_ras[:3, 3] = -60
    volume = slicer.util.addVolumeFromArray(
        values.astype(np.int16), ijkToRAS=to_ras, name="Balls")
    display = volume.GetDisplayNode()
    display.AutoWindowLevelOff()
    display.SetWindowLevel(260, 130)
    slicer.util.setSliceViewerLayers(background=volume, fit=True)
    return "x".join(map(str, volume.GetImageData().GetDimensions()))


def segment():
    global segmentation, millilitres
    from slicerweb import segment_editor
    segmentation = slicer.mrmlScene.AddNewNodeByClass(
        "vtkMRMLSegmentationNode", "Segmentation")
    segmentation.CreateDefaultDisplayNodes()
    editor = segment_editor.editor()
    editor.setup(segmentation.GetID(), volume.GetID())
    editor.addSegment()
    editor.threshold(120, 1000)
    segmentation.CreateClosedSurfaceRepresentation()
    segmentation.GetDisplayNode().SetOpacity3D(0.5)
    name = segmentation.GetSegmentation().GetNthSegmentID(0)
    voxels = slicer.util.arrayFromSegmentBinaryLabelmap(
        segmentation, name, volume).sum()
    millilitres = voxels * 1.5**3 / 1000
    expected = sum(4 / 3 * np.pi * radius**3 for _, radius in BALLS) / 1000
    if abs(millilitres / expected - 1) > 0.03:
        raise ValueError(f"{millilitres:.1f} ml, not {expected:.1f} ml")
    return f"{millilitres:.1f} ml; the balls have {expected:.1f} ml"


def place_point():
    global point
    point = slicer.mrmlScene.AddNewNodeByClass(
        "vtkMRMLMarkupsFiducialNode", "Point")
    point.CreateDefaultDisplayNodes()
    point.AddControlPoint(0, 0, 0, "Drag me")
    display = point.GetDisplayNode()
    display.SetSelectedColor(1, 0.85, 0.1)
    display.SetTextScale(2)


def create_views():
    import js
    ratio = js.devicePixelRatio
    manager = app.layoutManager()
    if not manager.attachSharedCanvas("#view", WIDTH * ratio, HEIGHT * ratio):
        raise RuntimeError("Slicer got no WebGL 2 context for the canvas")
    width, height = WIDTH * ratio / 2, HEIGHT * ratio / 2
    for name, (column, row) in VIEWS.items():
        # SlicerWeb puts controls of a module over a view here; we have none.
        overlay = js.document.createElement("div")
        overlay.setAttribute("data-view-overlay", name)
        overlay.hidden = True
        js.document.body.append(overlay)
        rectangle = [column * width, row * height, width - 2, height - 2]
        if not manager.attachView(name, "#view", rect=rectangle):
            raise RuntimeError(f"Slicer did not make the view {name}")
    slicer.util.setSliceViewerLayers(background=volume, fit=True)
    manager.view("1").ResetCamera(-1)
    return f"{len(VIEWS)} views on one canvas"


def draw():
    app.layoutManager().sharedCanvas().Render()


def summary():
    r, a, s = point.GetNthControlPointPositionWorld(0)
    return (f"segmentation of {millilitres:.1f} ml, "
            f"point at R {r:.1f}, A {a:.1f}, S {s:.1f} mm")


def process_events():
    # Slicer takes the mouse events itself.  Show where the point is, and let
    # the slices follow it.
    global shown
    text = summary()
    if text != shown:
        import js
        shown = text
        slicer.modules.markups.logic().JumpSlicesToLocation(
            *point.GetNthControlPointPositionWorld(0), False)
        js.document.getElementById("result").textContent = f"Ready: {text}"


shown = None
steps = [
    ["Start Slicer", start_slicer],
    ["Make an image with three balls", make_image],
    ["Segment the balls by threshold", segment],
    ["Place a point", place_point],
    ["Create the views", create_views],
    ["Draw the balls", draw],
]
