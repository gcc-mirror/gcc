// PR c++/123970
// { dg-do compile { target c++26 } }
// { dg-options "-fdump-tree-gimple" }

struct Empty {};
struct S { int a, b; };

template <class T>
void f_empty (T t) { auto [...x] = t; }
template void f_empty (Empty);

template <class T>
int f_ref (const T& s)
{
  const auto& [...xs] = s;
  return (xs + ... + 0) + static_cast<int> (sizeof... (xs));
}

template <class T>
constexpr int f_ce (T s)
{
  auto [...xs] = s;
  return (xs + ... + 0);
}

static_assert (f_ce (S { 1, 2 }) == 3);
int test (S s) { return f_ref (s) + f_ce (s); }

// { dg-final { scan-tree-dump-not "type_pack_expansion" "gimple" } }
