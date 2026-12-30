// A Python extension in C++, with the C API only: it uses the C++ library,
// numbers and strings, and turns a C++ exception into a Python one.
#define PY_SSIZE_T_CLEAN
#include <Python.h>

#include <numeric>
#include <stdexcept>
#include <string>
#include <vector>

static double mean(const std::vector<double> &values)
{
  if (values.empty())
    throw std::invalid_argument("mean of an empty sequence");
  return std::accumulate(values.begin(), values.end(), 0.0) / values.size();
}

static PyObject *py_mean(PyObject *, PyObject *argument)
{
  PyObject *sequence = PySequence_Fast(argument, "expected a sequence");
  if (!sequence)
    return nullptr;
  std::vector<double> values;
  for (Py_ssize_t i = 0; i < PySequence_Fast_GET_SIZE(sequence); ++i)
    values.push_back(PyFloat_AsDouble(PySequence_Fast_GET_ITEM(sequence, i)));
  Py_DECREF(sequence);
  if (PyErr_Occurred())
    return nullptr;
  try
  {
    return PyFloat_FromDouble(mean(values));
  }
  catch (const std::exception &e)
  {
    PyErr_SetString(PyExc_ValueError, e.what());
    return nullptr;
  }
}

static PyMethodDef methods[] = {
    {"mean", py_mean, METH_O, "Return the mean of a sequence of numbers."},
    {nullptr, nullptr, 0, nullptr}};

static PyModuleDef module = {PyModuleDef_HEAD_INIT, "guix_wasm_probe",
                             "Test extension.", -1, methods};

PyMODINIT_FUNC PyInit_guix_wasm_probe(void)
{
  return PyModule_Create(&module);
}
