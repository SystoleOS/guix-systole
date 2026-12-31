// The same as a module for Python:
//   filter_image(path) -> text, (nx, ny, nz), (sx, sy, sz), voxels
// with the voxels of the smoothed image as bytes of 32-bit floats.
#define PY_SSIZE_T_CLEAN
#include <Python.h>

#include "filters.h"

static PyObject * filter_image(PyObject *, PyObject * args)
{
  const char * path;
  if (!PyArg_ParseTuple(args, "s", &path))
    return nullptr;
  try
  {
    std::string text;
    const Image::Pointer image = filterImage(path, text);
    const auto region = image->GetLargestPossibleRegion();
    const auto size = region.GetSize();
    const auto spacing = image->GetSpacing();
    return Py_BuildValue(
      "s(nnn)(ddd)y#", text.c_str(), Py_ssize_t(size[0]), Py_ssize_t(size[1]),
      Py_ssize_t(size[2]), spacing[0], spacing[1], spacing[2],
      reinterpret_cast<const char *>(image->GetBufferPointer()),
      Py_ssize_t(region.GetNumberOfPixels() * sizeof(float)));
  }
  catch (const std::exception & error)
  {
    PyErr_SetString(PyExc_RuntimeError, error.what());
    return nullptr;
  }
}

static PyMethodDef methods[] = {
  { "filter_image", filter_image, METH_VARARGS, "Read an image and filter it." },
  { nullptr, nullptr, 0, nullptr } };

static PyModuleDef module = { PyModuleDef_HEAD_INIT, "itk_probe",
                              "Test of ITK.", -1, methods };

PyMODINIT_FUNC PyInit_itk_probe()
{
  return PyModule_Create(&module);
}
