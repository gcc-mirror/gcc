// C++26 P4466R2 - Selectively transparent using-declarators (response to FI-067)
// { dg-do compile { target c++26 } }
// { dg-additional-options "-fmodule-header" }
// { dg-module-cmi {} }

namespace NS { namespace N2 { struct S {}; } }
