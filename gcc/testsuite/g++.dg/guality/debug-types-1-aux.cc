namespace {
  struct S { int a : 3; int : 4; int b : 3; };
  enum E : unsigned long long { A = 0x200000000ULL };
  enum F : int { B = 1 };
}

__attribute__((used)) S s2 = { 1, 3 };
__attribute__((used)) E e2 = A;
__attribute__((used)) F f2 = B;
