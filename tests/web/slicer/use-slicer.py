"""Start Slicer in Pyodide, without a page, and use its scene, modules and files.

The numbers that are checked are known from the geometry, or from the array that
was put in.
"""
import os
import time

import numpy as np

import slicerweb

start = time.time()
app = slicerweb.initialize({"layout": "FourUp"})
import slicer
import vtk

print(f"Slicer {app.applicationVersion} started in {time.time() - start:.1f} s")
names = ("Volumes", "Models", "Markups", "Segmentations", "VolumeRendering",
         "Transforms", "Colors")
for name in names:
    assert app.moduleManager().isLoaded(name), f"{name} is not loaded"
    assert getattr(slicer.modules, name.lower()).logic(), f"{name} has no logic"
print("modules:", len(app.moduleManager().modulesNames()))

slices = slicer.mrmlScene.GetNodesByClass("vtkMRMLSliceNode")
assert slices.GetNumberOfItems() >= 3
factory = slicer.vtkMRMLSliceViewDisplayableManagerFactory.GetInstance()
for name in ("vtkMRMLMarkupsDisplayableManager",
             "vtkMRMLSegmentationsDisplayableManager2D"):
    assert factory.IsDisplayableManagerRegistered(name), name

os.makedirs("/tmp/out", exist_ok=True)

# A volume, written and read by ITK.
array = np.random.default_rng(1).integers(0, 100, (20, 30, 40)).astype(np.int16)
volume = slicer.util.addVolumeFromArray(array, name="Numbers")
volume.SetSpacing(0.5, 1, 2)
assert slicer.util.saveNode(volume, "/tmp/out/numbers.nrrd")
loaded = slicer.util.loadVolume("/tmp/out/numbers.nrrd")
assert np.array_equal(slicer.util.arrayFromVolume(loaded), array)
assert loaded.GetSpacing() == (0.5, 1, 2), loaded.GetSpacing()

# A model and a line.
sphere = vtk.vtkSphereSource()
sphere.Update()
model = slicer.modules.models.logic().AddModel(sphere.GetOutput())
assert slicer.util.saveNode(model, "/tmp/out/sphere.vtk")
line = slicer.mrmlScene.AddNewNodeByClass("vtkMRMLMarkupsLineNode")
line.AddControlPoint(0, 0, 0)
line.AddControlPoint(30, 40, 0)
length = line.GetMeasurement("length").GetValue()
assert abs(length - 50) < 1e-6, length
assert slicer.util.saveNode(line, "/tmp/out/line.mrk.json")
again = slicer.util.loadMarkups("/tmp/out/line.mrk.json")
assert again.GetNumberOfControlPoints() == 2

# A segmentation by threshold, and its surface.
from slicerweb import segment_editor

segmentation = slicer.mrmlScene.AddNewNodeByClass("vtkMRMLSegmentationNode")
editor = segment_editor.editor()
editor.setup(segmentation.GetID(), loaded.GetID())
editor.addSegment()
editor.threshold(50, 100)
segment = segmentation.GetSegmentation().GetNthSegmentID(0)
voxels = int(slicer.util.arrayFromSegmentBinaryLabelmap(
    segmentation, segment, loaded).sum())
assert voxels == int((array >= 50).sum()), voxels
assert segmentation.CreateClosedSurfaceRepresentation()
surface = vtk.vtkPolyData()
segmentation.GetClosedSurfaceRepresentation(segment, surface)
assert surface.GetNumberOfPoints() > 0

# The whole scene in one file, which LibArchive packs.
scene = {"fileName": "/tmp/out/scene.mrb"}
assert app.coreIOManager().saveNodes("SceneFile", scene)
slicer.mrmlScene.Clear(False)
assert app.coreIOManager().loadNodes("SceneFile", scene)
volumes = slicer.mrmlScene.GetNodesByClass("vtkMRMLScalarVolumeNode")
assert volumes.GetNumberOfItems() == 2, volumes.GetNumberOfItems()

print(f"{voxels} voxels above the threshold, "
      f"{surface.GetNumberOfPoints()} points on their surface")
print("OK")
