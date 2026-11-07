// PR c++/125359 & 111019

// Reduced testcase for PR125359

// { dg-do run }
// { dg-options "-std=gnu++20 -Os -save-temps" }
// { dg-skip-if "requires hosted libstdc++ for <string>" { ! hostedlib } }

#include <string>

std::string *p;

int
main ()
{
  std::string x ("hello");
  p = new std::string (static_cast<std::string &&> (x));
  return *p != "hello";
}

// { dg-final { scan-assembler-not "C4E" { target { ! comdat_group } } } }
// { dg-final { scan-assembler-not "D4E" { target { ! comdat_group } } } }
// { dg-final { scan-symbol {C1EO} } }
