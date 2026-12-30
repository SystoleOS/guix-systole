// Load a side module, call it, and catch an exception it throws.
#include <dlfcn.h>
#include <iostream>
#include <stdexcept>

int main()
{
  void *side = dlopen("/side.wasm", RTLD_NOW);
  if (!side)
  {
    std::cerr << dlerror() << std::endl;
    return 1;
  }
  auto twice = reinterpret_cast<int (*)(int)>(dlsym(side, "side_twice"));
  std::cout << "twice(21) = " << twice(21);
  try
  {
    twice(-1);
  }
  catch (const std::invalid_argument &e)
  {
    std::cout << ", caught " << e.what();
  }
  std::cout << std::endl;
  return 0;
}
