// { dg-do run }
// { dg-options "-g -gdwarf-5 -fdebug-types-section" }
// { dg-additional-sources "debug-types-1-aux.cc" }

namespace {
  struct S { int a : 3; int : 2; int b : 3; };
  enum E : unsigned long long { A = 0x100000000ULL };
  enum class F : int { B = 1 };
}

__attribute__((used)) S s1 = { 1, 2 };
__attribute__((used)) E e1 = A;
__attribute__((used)) F f1 = F::B;

int
main ()
{
  return 0; // { dg-final { gdb-test . "s2.b" "3" } }
	    // { dg-final { gdb-test .-1 "e2" "e1" } }
	    // { dg-final { gdb-test .-2 "type:f2" "enum (anonymous namespace)::F : int { (anonymous namespace)::B = 1 }" } }
}
