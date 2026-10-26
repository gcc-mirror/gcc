#ifdef FILL
# define _GLIBCXX_HASH_CLEAR_THRESHOLD ~0ULL
#else
# define _GLIBCXX_HASH_CLEAR_THRESHOLD 0
#endif
// #include "../../../../include/bits/hashtable.h"
#include <unordered_set>
#include <atomic>

void bench(std::size_t size, unsigned element_count,
    std::atomic<int>& flag, unsigned& count)
{
  std::unordered_set<std::size_t> set; set.rehash(size);
  std::size_t step = size / element_count;
  while (!flag.load(std::memory_order::acquire))
    {
      for (std::size_t i = 0; i != element_count; ++i)
	set.insert(i * step);
      set.clear();
      ++count;
    }
}
