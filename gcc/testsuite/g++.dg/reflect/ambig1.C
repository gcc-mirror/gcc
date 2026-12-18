// { dg-do compile { target c++26 } }

namespace A {
  int a;
}
namespace B {
  long a;
}
using namespace A;
using namespace B;
constexpr auto b = ^^a;	// { dg-error "reference to 'a' is ambiguous" }
