// C++26 P4466R2 - Selectively transparent using-declarators (response to FI-067)
// Reflection-name lookup that triggers module lazy loading must not run
// with cp_preserve_using_decl set: streaming a lazily loaded binding
// can encounter a non-reflection-transparent using-declaration and must
// not mishandle it.
// { dg-do compile { target c++26 } }
// { dg-additional-options "-fmodules" }

import M;
namespace A { int S; }
namespace NS { using A::S; }
constexpr auto r = ^^NS::foo;
