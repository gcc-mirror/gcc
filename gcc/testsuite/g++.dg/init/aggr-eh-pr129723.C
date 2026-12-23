// PR c++/129723
// { dg-do run { target c++11 } }

int dtors;

struct B {
  B() {}
  ~B() noexcept(false) { throw 123; }
};

struct S {
  S() {}
  S(const B&) {}
  ~S() { ++dtors; }
};

void foo() {
  S s[1]{B()};
}

int main() {
  try { foo(); } catch (int) { }
  return dtors != 1;
}
