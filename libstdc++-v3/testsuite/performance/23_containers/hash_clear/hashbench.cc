#include <iostream>
#include <atomic>
#include <cstdint>
#include <pthread.h>
#include <sched.h>
#include <stdlib.h>
#include <time.h>

const std::size_t l3_cache_size = CACHE_SIZE * 1024 * 1024;
const unsigned cacheline_size = CACHELINE;
const unsigned first_core = FIRST_CORE;
const unsigned threads = THREADS;

unsigned buckets = l3_cache_size  / sizeof(int*);
unsigned ratio = 16;  // buckets per element
alignas(cacheline_size) std::atomic<int> stop_flag{0};

struct alignas(cacheline_size) Ctx
{
  unsigned id;
  unsigned count = 0;
  ::pthread_t thr{};
};

struct alignas(cacheline_size) Cacheline
{
  std::atomic<unsigned> words[cacheline_size / sizeof(unsigned)];
};

void* run(void* in)
{
  auto& ctx = *(Ctx*)in;
  if (ctx.id >= ::threads) exit(1);
  ::cpu_set_t cpu_set; CPU_ZERO(&cpu_set);
  CPU_SET(first_core + ctx.id, &cpu_set);
  if (0 != ::pthread_setaffinity_np(ctx.thr, sizeof(cpu_set), &cpu_set))
    ::exit(1);
  const std::size_t size = l3_cache_size / cacheline_size;
  if (ctx.id != 0)
    {
      // Clobber L3 cache continually.
      Cacheline* a = new Cacheline[size];
      while (!stop_flag.load(std::memory_order::acquire)) {
	// walk through memory clobbering each cache line.
	for (std::size_t i = 0; i != size; ++i) {
	  a[i].words[0].store(i+ctx.count, std::memory_order::relaxed);
	}
	++ctx.count;
      }
    }
  else
    {
      void bench(std::size_t, unsigned, std::atomic<int>&, unsigned&);
      bench(buckets, buckets/ratio, stop_flag, ctx.count);
    }
  ::pthread_exit(nullptr);
}

int main(int ac, char** av)
{
  if (ac > 1) buckets = ::atoi(av[1]);
  if (buckets < 1000) exit(1);
  if (ac > 2) ratio = ::atoi(av[2]);
  if (ratio < 1) exit(1);
  Ctx ctxs[::threads];
  for (unsigned id = ::threads; id-- != 0;)
    {
      ctxs[id].id = id;
      if (0 != ::pthread_create(&ctxs[id].thr, nullptr, ::run, ctxs + id))
	exit(1);
    }
  ::timespec time{::time_t(1),{}};
  ::nanosleep(&time, nullptr);
  stop_flag.store(1, std::memory_order::release);
  for (auto& ctx : ctxs)
    ::pthread_join(ctx.thr, nullptr);
  std::cout << ctxs[0].count << " \n";
}
