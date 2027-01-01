# Test of a Slicer extension package with only the modules it depends on, run
# by Slicer itself with its main window, in a profile WITHOUT slicer-bundle:
#
#   guix shell -L systole --pure slicer-elastix-5.12 xvfb-run bash coreutils -- \
#     sh -c 'HOME=$(mktemp -d) xvfb-run -a Slicer --no-splash \
#              --python-script tests/slicer/extension-test.py'
#
# In a profile with slicer-bundle every Slicer module is there, so an extension
# that uses one its package does not propagate works by luck.  This checks that
# every module found is loaded (one with a missing dependency is not), that
# nothing failed at startup, that the GUI of every module is set up without
# errors, and that the widgets all .ui files name exist, also those of dialogs.  It does not press any button: a module used only when a computation
# runs still needs a trial by hand (or the extension's own tests).  Prints one
# "EXTENSION ok|FAIL <check>" line per check and exits with status 1 if any
# fails.

import glob
import io
import os
import re
import sys
import traceback

import qt
import slicer

PROBLEM = re.compile(
    r"Traceback|No module named|has no attribute|QFormBuilder was unable"
    r"|[Ff]ailed to (load|instantiate|import)|cannot be (loaded|instantiated)"
    r"|[Mm]issing dependenc")

factory = slicer.app.moduleManager().factoryManager()
log = slicer.app.errorLogModel()
results = []


def check(name, fn):
    try:
        results.append((True, name, fn()))
    except Exception:
        results.append((False, name, traceback.format_exc().strip().splitlines()[-1]))


def log_problems(first):
    texts = (log.logEntryDescription(i) for i in range(first, log.logEntryCount()))
    return [" ".join(t.split())[:300] for t in texts if PROBLEM.search(t)]


def modules_loaded():
    loaded = set(factory.loadedModuleNames())
    missing = sorted(set(factory.registeredModuleNames()) - loaded)
    assert not missing, "not loaded: " + ", ".join(missing)
    return ", ".join(sorted(loaded))


def startup():
    problems = log_problems(0)
    assert not problems, " | ".join(problems)
    return "no errors"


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
    # Errors in the setup of a scripted module are printed on sys.stderr; Qt
    # messages go to the error log.
    first = log.logEntryCount()
    problems = []
    names = sorted(factory.loadedModuleNames())
    for name in names:
        tee = Tee(sys.stderr)
        sys.stderr = tee
        try:
            slicer.util.selectModule(name)
            slicer.app.processEvents()
        except Exception as error:
            problems.append(f"{name}: {error}")
        finally:
            sys.stderr = tee.stream
        text = "".join(tee.text).strip()
        if "Traceback" in text:
            problems.append(f"{name}: {text.splitlines()[-1]}")
    problems += log_problems(first)
    assert not problems, " | ".join(problems)
    return f"{len(names)} modules shown"


def ui_widgets():
    available = set(qt.QUiLoader().availableWidgets())
    directories = {os.path.dirname(slicer.util.modulePath(name))
                   for name in factory.loadedModuleNames()
                   if slicer.util.modulePath(name).endswith(".py")}
    files = [f for d in directories
             for f in glob.glob(d + "/**/*.ui", recursive=True)]
    missing = set()
    for file in files:
        with open(file, encoding="utf-8") as stream:
            for name in re.findall(r'<widget class="((?:qMRML|qSlicer|ctk)\w+)"',
                                   stream.read()):
                if name not in available:
                    missing.add(f"{name} ({os.path.basename(file)})")
    assert not missing, "no such widget: " + ", ".join(sorted(missing))
    return f"{len(files)} files"


check("every module is loaded", modules_loaded)
check("startup", startup)
check("GUI of every module", module_guis)
check("widgets of the .ui files", ui_widgets)

for ok, name, detail in results:
    print("EXTENSION", "ok  " if ok else "FAIL", name, "-", detail)
sys.stdout.flush()
slicer.app.exit(0 if all(ok for ok, _, _ in results) else 1)
