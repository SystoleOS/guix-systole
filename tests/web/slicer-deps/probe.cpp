// Use each library a little.  Every function returns a text.
#define PY_SSIZE_T_CLEAN
#include <Python.h>

#include <ModuleDescription.h>
#include <ModuleDescriptionParser.h>
#include <archive.h>
#include <archive_entry.h>
#include <json/json.h>
#include <rapidjson/document.h>
#include <teem/biff.h>
#include <teem/nrrd.h>
#include <vtkAddonMathUtilities.h>
#include <vtkMatrix4x4.h>
#include <vtkNew.h>

#include <fstream>
#include <sstream>
#include <stdexcept>
#include <vector>

double scale(int argc, char * argv[]);
std::string programName();

static void check(bool condition, const std::string & message)
{
  if (!condition)
    throw std::runtime_error(message);
}

// Write a compressed NRRD file and read it.
static std::string testTeem()
{
  const char * path = "/tmp/probe.nrrd";
  std::vector<float> values = { 1, 2, 3, 4, 5, 6.5 };
  Nrrd * image = nrrdNew();
  size_t size[2] = { 3, 2 };
  check(!nrrdWrap_nva(image, values.data(), nrrdTypeFloat, 2, size), "nrrdWrap");
  NrrdIoState * state = nrrdIoStateNew();
  check(!nrrdIoStateEncodingSet(state, nrrdEncodingGzip), "no gzip in teem");
  check(!nrrdSave(path, image, state), "nrrdSave");
  nrrdIoStateNix(state);
  nrrdNix(image);

  image = nrrdNew();
  if (nrrdLoad(image, path, nullptr))
    throw std::runtime_error(biffGetDone(NRRD));
  double sum = 0;
  for (size_t i = 0; i < nrrdElementNumber(image); ++i)
    sum += static_cast<float *>(image->data)[i];
  std::ostringstream text;
  text << image->axis[0].size << "x" << image->axis[1].size << " sum " << sum;
  nrrdNuke(image);
  return text.str();
}

// Write a compressed zip file and read it, as Slicer's scene files are.
static std::string testLibArchive()
{
  const char * path = "/tmp/probe.zip";
  const std::string content(10000, 'x');
  struct archive * writer = archive_write_new();
  archive_write_set_format_zip(writer);
  check(archive_write_zip_set_compression_deflate(writer) == ARCHIVE_OK, "no deflate");
  check(archive_write_open_filename(writer, path) == ARCHIVE_OK, "open to write");
  struct archive_entry * entry = archive_entry_new();
  archive_entry_set_pathname(entry, "scene/scene.mrml");
  archive_entry_set_size(entry, content.size());
  archive_entry_set_filetype(entry, AE_IFREG);
  archive_entry_set_perm(entry, 0644);
  check(archive_write_header(writer, entry) == ARCHIVE_OK, "header");
  check(archive_write_data(writer, content.data(), content.size()) == la_ssize_t(content.size()),
        "data");
  archive_entry_free(entry);
  check(archive_write_free(writer) == ARCHIVE_OK, "close");
  std::ifstream file(path, std::ios::ate | std::ios::binary);
  check(file.tellg() > 0 && file.tellg() < 1000, "the archive is not compressed");

  struct archive * reader = archive_read_new();
  archive_read_support_format_all(reader);
  archive_read_support_filter_all(reader);
  check(archive_read_open_filename(reader, path, 4096) == ARCHIVE_OK, "open to read");
  check(archive_read_next_header(reader, &entry) == ARCHIVE_OK, "next header");
  std::string text = archive_entry_pathname(entry);
  std::string back(content.size() + 1, 0);
  back.resize(archive_read_data(reader, back.data(), back.size()));
  check(back == content, "other content");
  archive_read_free(reader);
  return text + " " + std::to_string(back.size());
}

// Write JSON with JsonCpp and read it with RapidJSON.
static std::string testJson()
{
  Json::Value root;
  root["name"] = "markups";
  root["points"].append(1.5);
  root["points"].append(2.5);
  const std::string written = Json::writeString(Json::StreamWriterBuilder(), root);
  rapidjson::Document document;
  check(!document.Parse(written.c_str()).HasParseError(), "RapidJSON: " + written);
  std::ostringstream text;
  text << document["name"].GetString() << " "
       << document["points"][0].GetDouble() + document["points"][1].GetDouble();
  return text.str();
}

static std::string testModuleDescription(const char * xml)
{
  ModuleDescription description;
  ModuleDescriptionParser parser;
  check(parser.Parse(xml, description) == 0, "cannot parse the description");
  check(programName() == "1.0", "tclap");
  char name[] = "scale", factor[] = "--factor", three[] = "3";
  char * arguments[] = { name, factor, three, nullptr };
  std::ostringstream text;
  text << description.GetTitle() << " "
       << description.GetParameterGroups()[0].GetParameters().size()
       << " parameters, result " << scale(3, arguments);
  return text.str();
}

static std::string testVtkAddon()
{
  vtkNew<vtkMatrix4x4> matrix;
  matrix->SetElement(0, 3, 7);
  vtkNew<vtkMatrix4x4> back;
  check(vtkAddonMathUtilities::FromString(
          back, vtkAddonMathUtilities::ToString(matrix)), "FromString");
  check(vtkAddonMathUtilities::MatrixAreEqual(matrix, back), "other matrix");
  return "matrix " + std::to_string(int(back->GetElement(0, 3)));
}

static PyObject * run(PyObject *, PyObject * args)
{
  const char *name, *text = "";
  if (!PyArg_ParseTuple(args, "s|s", &name, &text))
    return nullptr;
  try
  {
    const std::string test = name;
    std::string result;
    if (test == "teem") result = testTeem();
    else if (test == "libarchive") result = testLibArchive();
    else if (test == "json") result = testJson();
    else if (test == "module") result = testModuleDescription(text);
    else if (test == "vtkAddon") result = testVtkAddon();
    else throw std::runtime_error("no such test: " + test);
    return PyUnicode_FromString(result.c_str());
  }
  catch (const std::exception & error)
  {
    PyErr_SetString(PyExc_RuntimeError, error.what());
    return nullptr;
  }
}

static PyMethodDef methods[] = {
  { "run", run, METH_VARARGS, "Run a test." }, { nullptr, nullptr, 0, nullptr } };
static PyModuleDef module = { PyModuleDef_HEAD_INIT, "slicer_deps_probe",
                              "Test of Slicer's libraries.", -1, methods };

PyMODINIT_FUNC PyInit_slicer_deps_probe()
{
  return PyModule_Create(&module);
}
