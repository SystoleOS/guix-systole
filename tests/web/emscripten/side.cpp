// A shared side module; main.cpp loads it with dlopen.
#include <stdexcept>
#include <string>

extern "C" int side_twice(int value)
{
  if (value < 0)
    throw std::invalid_argument("negative: " + std::to_string(value));
  return 2 * value;
}
