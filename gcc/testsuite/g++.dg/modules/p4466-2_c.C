// C++26 P4466R2 - Selectively transparent using-declarators (response to FI-067)
// { dg-do compile { target c++26 } }
// { dg-additional-options "-fmodules" }
// { dg-module-cmi m6 }

export module m6;
export import "p4466-2_a.H";
export namespace NS { using N2::S; }
