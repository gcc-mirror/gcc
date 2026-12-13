// PR c++/128633
// { dg-do compile { target c++11 } }

struct S { unsigned long long s : 33; };
struct T { long long t : 34; };

constexpr unsigned long long
foo (S s)
{
  return (true ? s.s : s.s) * 2;
}

static_assert (foo (S { 1ULL << 32 }) == 8589934592ULL, "");

constexpr long long
bar (T t)
{
  return (true ? t.t : t.t) * 2;
}

static_assert (bar (T { 8589934591LL }) == 17179869182LL, "");
