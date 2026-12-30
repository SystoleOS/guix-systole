// WebAssembly exceptions, C++ unwinding and longjmp, as used by Pyodide:
// -fwasm-exceptions -sSUPPORT_LONGJMP=wasm.
#include <csetjmp>
#include <iostream>
#include <map>
#include <stdexcept>
#include <string>
#include <vector>

static int destroyed = 0;

struct Guard
{
  ~Guard() { ++destroyed; }
};

static void fail(int depth)
{
  Guard guard;
  if (depth == 0)
    throw std::runtime_error("thrown");
  fail(depth - 1);
}

static std::jmp_buf jump;

int main()
{
  std::string caught;
  try
  {
    fail(3);
  }
  catch (const std::exception &e)
  {
    caught = e.what();
  }

  // Thrown by the C++ library, not by this program.
  bool out_of_range = false;
  try
  {
    std::vector<int>(2).at(5);
  }
  catch (const std::out_of_range &)
  {
    out_of_range = true;
  }

  volatile int jumped = 0;
  if (setjmp(jump) == 0)
    std::longjmp(jump, 1);
  else
    jumped = 1;

  std::map<std::string, int> results{
      {"destroyed", destroyed}, {"jumped", jumped}, {"range", out_of_range}};
  std::cout << caught;
  for (const auto &[name, value] : results)
    std::cout << " " << name << "=" << value;
  std::cout << std::endl;
  return 0;
}
