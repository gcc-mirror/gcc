#ifdef FILL
# define _GLIBCXX_HASH_CLEAR_THRESHOLD ~0ULL
#else
# define _GLIBCXX_HASH_CLEAR_THRESHOLD 0
#endif
// #include "../../../../include/bits/hashtable.h"
#include <string>
#include <atomic>
#include <unordered_set>
#include <functional>
#include <charconv>

struct S
{
  std::string s{"abcdefghijklmnop"};
  S(unsigned n) { std::to_chars(&s[0], &s[s.size()], n); }
  bool operator==(S const&) const = default;
};
namespace std
{
  template <> struct hash<S>
  {
    static std::size_t operator()(S const& s)
      { return std::hash<std::string>{}(s.s); }
  };
}
void bench(std::size_t size, unsigned element_count,
    std::atomic<int>& flag, unsigned& count)
{
  std::unordered_set<S> set; set.rehash(size);
  while (!flag.load(std::memory_order::acquire))
    {
      for (std::size_t i = 0; i != element_count; ++i)
	set.emplace(i);
      set.clear();
      ++count;
    }
}
