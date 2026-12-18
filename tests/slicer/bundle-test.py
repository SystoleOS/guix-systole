# Test of a Slicer profile with module packages (e.g. slicer-bundle-5.12),
# run by Slicer itself with its main window:
#
#   xvfb-run -a Slicer --no-splash --python-script bundle-test.py
#
# Where smoke-test.py checks the application alone, this checks what the
# module packages add: their Qt designer plugins, which the .ui files of
# scripted modules need, and the GUI of every module.  Prints one
# "BUNDLE ok|FAIL <check>" line per check and exits with status 1 if any
# check fails.  Messages that are expected from Slicer itself (e.g. "failed:
# MRMLSliceNode is invalid" when the View Controllers module is shown) are not
# checked; see NOTES of the packaging work for their classification.

import io
import sys
import traceback

import qt
import slicer

results = []


def check(name, fn):
    try:
        detail = fn()
        results.append((True, name, detail))
    except Exception:
        results.append((False, name, traceback.format_exc().strip().splitlines()[-1]))


# A widget of the Qt designer plugin of each module package that has one.
# Without the plugin, QUiLoader creates the base class of the widget instead,
# and the module fails in setup (e.g. DICOM: "QTreeView has no attribute named
# 'setMRMLScene'").
DESIGNER_WIDGETS = {
    "Colors": "qMRMLColorLegendDisplayNodeWidget",
    "DICOM": "qSlicerDICOMTagEditorWidget",
    "Markups": "qSlicerSimpleMarkupsWidget",
    "Models": "qMRMLModelDisplayNodeWidget",
    "Plots": "qMRMLPlotChartPropertiesWidget",
    "Segmentations": "qMRMLSegmentSelectorWidget",
    "SubjectHierarchy": "qMRMLSubjectHierarchyTreeView",
    "Tables": "qSlicerTableColumnPropertiesWidget",
    "Terminologies": "qSlicerTerminologyNavigatorWidget",
    "Texts": "qMRMLTextWidget",
    "Transforms": "qMRMLTransformDisplayNodeWidget",
    "Units": "qMRMLUnitWidget",
    "VolumeRendering": "qMRMLVolumePropertyNodeWidget",
    "Volumes": "qSlicerDiffusionTensorVolumeDisplayWidget",
}

module_names = sorted(slicer.app.moduleManager().modulesNames())


def designer_plugins():
    available = set(qt.QUiLoader().availableWidgets())
    expected = {m: w for m, w in DESIGNER_WIDGETS.items() if m in module_names}
    assert expected, "none of the modules with designer plugins is loaded"
    missing = sorted(f"{w} ({m})" for m, w in expected.items() if w not in available)
    assert not missing, "no designer plugin for " + ", ".join(missing)
    return f"{len(expected)} modules"


class Tee(io.TextIOBase):
    """Write to STREAM and keep a copy of what was written."""

    def __init__(self, stream):
        self.stream = stream
        self.text = []

    def write(self, s):
        self.text.append(s)
        return self.stream.write(s)

    def flush(self):
        self.stream.flush()


def module_guis():
    # Errors in the setup of a scripted module are printed by PythonQt as a
    # Python traceback on sys.stderr; Qt messages go to the error log.
    log = slicer.app.errorLogModel()
    first = log.logEntryCount()
    tee = Tee(sys.stderr)
    sys.stderr = tee
    try:
        for name in module_names:
            slicer.util.selectModule(name)
            slicer.app.processEvents()
    finally:
        sys.stderr = tee.stream
    slicer.util.selectModule("Welcome")
    problems = []
    stderr = "".join(tee.text)
    if "Traceback" in stderr:
        problems.append("Python errors: " + " | ".join(
            line.strip() for line in stderr.splitlines()
            if line and not line.startswith(" ") and not line.startswith("Traceback")))
    for i in range(first, log.logEntryCount()):
        text = log.logEntryDescription(i)
        if "QFormBuilder was unable" in text or "Traceback" in text:
            problems.append(text.strip().splitlines()[0])
    assert not problems, "; ".join(problems)
    return f"{len(module_names)} modules shown"


def dicom_database():
    if "DICOM" not in module_names:
        return "no DICOM module"
    # On a first run the default database folder does not exist yet, and the
    # DICOM module offers to create it (as upstream; the SQL "Driver not
    # loaded" messages of that first visit come from queries on the closed
    # database): create it as the "Create new database" button does.
    if not slicer.dicomDatabase.isOpen:
        slicer.modules.DICOMInstance.browserWidget.createNewDatabaseDirectory()
    db = slicer.dicomDatabase
    assert db is not None and db.isOpen, "the DICOM database is not open"
    return db.databaseFilename


check("designer plugins of the modules", designer_plugins)
check("GUI of every module", module_guis)
check("DICOM database", dicom_database)

for ok, name, detail in results:
    print("BUNDLE", "ok  " if ok else "FAIL", name, "-", detail)
sys.stdout.flush()
slicer.app.exit(0 if all(ok for ok, _, _ in results) else 1)
