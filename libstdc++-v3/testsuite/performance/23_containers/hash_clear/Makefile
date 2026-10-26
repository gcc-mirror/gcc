CACHE_SIZE=16 # Megabytes of L3 cache.
THREADS=4     # Assume a 4-way cache
FIRST_CORE=0  # Run on cores [0..THREADS).
CACHELINE=64  # Size of cache line, 128 on POWER.

THR_N=-DTHREADS=$(THREADS)
THR_1=-DTHREADS=1
# CXX=
CXXFLAGS=-W -Wall -O2 -g \
  -DCACHELINE=$(CACHELINE) \
  -DCACHE_SIZE=$(CACHE_SIZE) \
  -DFIRST_CORE=$(FIRST_CORE)

run: all; bash run

ALL =	bench_int_walk \
	bench_int_fill \
	bench_str_walk \
	bench_str_fill \
	bench_int_walk_nc \
	bench_int_fill_nc \
	bench_str_walk_nc \
	bench_str_fill_nc

all: $(ALL)
clean:; rm -f $(ALL)

# These run with one or more threads clobbering cache

bench_int_walk: bench_int.cc hashbench.cc
	$(CXX) $(CXXFLAGS) $(THR_N) -o $@ $^

bench_int_fill: bench_int.cc hashbench.cc
	$(CXX) $(CXXFLAGS) $(THR_N) -DFILL -o $@ $^

bench_str_walk: bench_str.cc hashbench.cc
	$(CXX) $(CXXFLAGS) $(THR_N) -o $@ $^

bench_str_fill: bench_str.cc hashbench.cc
	$(CXX) $(CXXFLAGS) $(THR_N) -DFILL -o $@ $^

# These run without cache interference.

bench_int_walk_nc: bench_int.cc hashbench.cc
	$(CXX) $(CXXFLAGS) $(THR_1) -o $@ $^

bench_int_fill_nc: bench_int.cc hashbench.cc
	$(CXX) $(CXXFLAGS) $(THR_1) -DFILL -o $@ $^

bench_str_walk_nc: bench_str.cc hashbench.cc
	$(CXX) $(CXXFLAGS) $(THR_1) -o $@ $^

bench_str_fill_nc: bench_str.cc hashbench.cc
	$(CXX) $(CXXFLAGS) $(THR_1) -DFILL -o $@ $^
