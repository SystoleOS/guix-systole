#include "filters.h"

#include <iostream>

int main(int, char ** argv)
{
  std::string text;
  filterImage(argv[1], text);
  std::cout << text;
}
