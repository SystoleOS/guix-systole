// A second user of tclap in the same library: without SlicerWeb's patch the
// methods of its class CmdLine would be defined twice.
#include <tclap/CmdLine.h>

std::string programName()
{
  TCLAP::CmdLine line("test", ' ', "1.0");
  return line.getVersion();
}
