// What a command-line module of Slicer does with its arguments.
#include "ScaleCLP.h"

static double sum;

static int run(int argc, char * argv[])
{
  PARSE_ARGS;
  sum = 0;
  for (const double value : values)
    sum += factor * value;
  return EXIT_SUCCESS;
}

double scale(int argc, char * argv[])
{
  return run(argc, argv) == EXIT_SUCCESS ? sum : -1;
}
