// Shared "header" for declone8.C and declone8-b.cc; declone6.h with the cdtors
// marked noclone, which is the only part that matters here.
//
// noclone makes tree_versionable_function_p false, so maybe_clone_body asks
// maybe_thunk_body to thunk with force set: the ordinary clone path cannot be
// used for such a function, because it would have to make multiple copies of a
// body it is not allowed to copy, and sorry()s instead.  Thunking is therefore
// compulsory here rather than an optimisation, and the unified body it branches
// to has to come from somewhere.
//
// Shaped after std::basic_string

template <typename T>
struct B
{
  T n;

  __attribute__((noclone)) constexpr B (T x) : n (x)
  {
    for (int i = 0; i < 16; i++)
      n += (x ^ i) + (n >> 1);
  }

  __attribute__((noclone)) constexpr ~B () { n = 0; }
};

// The constant-expression use, before the declaration below.
constexpr int b_probe = B<int> (1).n;

// Only now: "do not instantiate the definitions here."
extern template struct B<int>;
