// PR c++/125359 & 111019

// The LTO suite does not normally cover -Os -lto
// { dg-do run }
// { dg-require-effective-target lto }
// { dg-options "-std=gnu++20 -Os -flto -fstrict-aliasing" }
// { dg-skip-if "requires hosted libstdc++ for cassert" { ! hostedlib } }

#include <cassert>
#include <memory>
#include <string>

class Base
{
public:
  Base* previous = nullptr;
  Base* next = nullptr;
  Base* target = nullptr;
};

class Target : public Base
{
public:
  __attribute__((always_inline)) ~Target()
  {
    while (this->next)
    {
      Base* n = this->next;

      if (n->previous)
        n->previous->next = n->next;
      if (n->next)
        n->next->previous = n->previous;
      n->previous = nullptr;
      n->next = nullptr;
      n->target = nullptr;
    }
  }
};

template <typename T>
class TargetWithData final : public Target
{
public:
  TargetWithData(T data)
    : data(data)
  {}
  T data;
};

void test()
{
  Base ptr;
  {
    auto data = std::make_unique<TargetWithData<std::string>>(std::string("asdf"));
    ptr.target = &*data;
    ptr.previous = &*data;
    data->next = &ptr;

    assert(ptr.target != nullptr);
  }
  assert(ptr.target == nullptr);
}

int main(int, char**)
{
  test();
  return 0;
}

// { dg-final { scan-symbol {C1EO} } }

// No unified body is left in the program as a global definition.  This is the
// only form of that assertion which survives -flto, there being no per-TU
// assembly to scan; the symbol it bears on here is the unique_ptr D4, which is
// hidden in the pre-LTO assembly and local after LTO has privatised it.
// Restricted to Darwin for the same reason as the other declone cases: the
// assertion reads nm's letter case, which only tracks hiding on a target
// where a hidden definition is made local.
// { dg-final { scan-symbol-not {[ \t][TW][ \t][^\n]*_Z[^\n]*[CD]4E} { target *-*-darwin* } } }
