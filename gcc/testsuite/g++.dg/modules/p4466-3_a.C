// C++26 P4466R2 - Selectively transparent using-declarators (response to FI-067)
// { dg-do compile { target c++26 } }
// { dg-additional-options "-fmodules -Wno-global-module" }
// { dg-module-cmi M }

module;
namespace NS { struct S {}; }
export module M;
export namespace NS { void foo (S); }
