// PR c++/129232
// { dg-do compile { target c++26 } }
// { dg-additional-options "-fcontracts" }

constexpr int add1 (const int x) post (r : r == x + 1)
{
  return x + 1;
}

template <typename T>
struct Box {
  T value;

  constexpr T get () const pre (value > 0) post (r : r == value)
  {
    return value;
  }
};

static_assert (add1 (41) == 42);
static_assert (Box<int>{7}.get () == 7);

int runtime_call (int x)
{
  return add1 (x) + Box<int>{x}.get ();
}
