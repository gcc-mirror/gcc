// { dg-do run { target c++11 } }
// { dg-require-atomic-builtins "" }

#include <atomic>
#include <cstring>
#include <testsuite_hooks.h>

// libstdc++/60658

struct alignas(4) Foo {
  char buf;
};

int
main ()
{
  std::atomic<Foo> f(Foo{'z'});
  // Simulate atomic that contains non-zero padding bits,
  // that can be produced by TU compiled with GCC<=12.
  std::memset(reinterpret_cast<char*>(&f) + 1, 'a', sizeof(Foo) - 1);
  VERIFY(f.load().buf == 'z');

  Foo expected{'z'};
#ifdef _GLIBCXX_FORCE_ATOMIC_CMPXCHG_COMPAT
  // compare_exchange handles non_zero padding bits, and if
  // comparison of object representation fails, then clears
  // padding bits for loaded value
  VERIFY( f.compare_exchange_strong(expected, {}) );
#else
  // compare_exchange assumes that padding bits of stored object
  // are cleared and unconditionally clears one in expected before
  // comparing against object representation, never finishes if they
  // stored padding bits are non-zero
  for (int i = 0; i < 100; ++i)
    VERIFY( !f.compare_exchange_strong(expected, {}) );
#endif
}
