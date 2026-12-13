# Smoke test of a Slicer application package, run by Slicer itself:
#
#   QT_QPA_PLATFORM=offscreen Slicer --no-splash --python-script smoke-test.py
#
# Checks what the application alone provides (no module packages, no
# network): the Python environment, the MRML scene, and the modules built
# into the application.  Prints one "SMOKE ok|FAIL <check>" line per check
# and exits with status 1 if any check fails.

import sys
import traceback

import slicer

results = []


def check(name, fn):
    try:
        detail = fn()
        results.append((True, name, detail))
    except Exception:
        results.append((False, name, traceback.format_exc().strip().splitlines()[-1]))


def imports():
    import ctk, numpy, qt, vtk, slicer.util  # noqa: F401
    return f"vtk {vtk.vtkVersion.GetVTKVersion()}, numpy {numpy.__version__}"


def modules():
    names = slicer.app.moduleManager().modulesNames()
    assert len(names) > 0, "no module loaded"
    for m in ("Data", "Volumes", "Models", "Transforms"):
        assert m in names, f"module {m} missing"
    return f"{len(names)} modules"


def scene():
    import numpy as np
    vol = slicer.mrmlScene.AddNewNodeByClass("vtkMRMLScalarVolumeNode", "smoke")
    a = np.zeros((8, 8, 8), dtype=np.int16)
    a[2:6, 2:6, 2:6] = 7
    slicer.util.updateVolumeFromArray(vol, a)
    assert int(slicer.util.arrayFromVolume(vol).sum()) == 7 * 64
    return vol.GetClassName()


def version():
    return slicer.app.applicationVersion


check("python imports", imports)
check("modules", modules)
check("MRML scene and volume arrays", scene)
check("application version", version)

for ok, name, detail in results:
    print("SMOKE", "ok  " if ok else "FAIL", name, "-", detail)
sys.stdout.flush()
slicer.app.exit(0 if all(ok for ok, _, _ in results) else 1)
