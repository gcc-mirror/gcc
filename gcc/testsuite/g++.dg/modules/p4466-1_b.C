// C++26 P4466R2 - Selectively transparent using-declarators (response to FI-067)
// { dg-do compile { target c++26 } }
// { dg-additional-options "-fmodules" }

import foo;
constexpr auto R1 = ^^NS::f;
constexpr auto R2 = ^^NS::g;
constexpr auto R3 = ^^NS::E1;		// { dg-error "'\\\^\\\^' cannot be applied to a using-declaration" }
constexpr auto R4 = ^^NS::E2;		// { dg-error "'\\\^\\\^' cannot be applied to a using-declaration" }
constexpr auto R5 = ^^NS::Sibling::f;	// { dg-error "'\\\^\\\^' cannot be applied to a using-declaration" }
constexpr auto R6 = ^^NS::Inline::g;	// { dg-error "'\\\^\\\^' cannot be applied to a using-declaration" }
