// { dg-do compile }
// { dg-additional-options "-fdump-tree-gimple" }
// { dg-additional-options "-Wno-deprecated-openmp" }
// Test implicit marking of declare target to.

int foo () { return 1; }
int bar () { return 2; }	// Implicitly marked (due to b)
int baz () { return 3; }	// Implicitly marked (due to d via c)
int qux () { return 4; }	// Implicitly marked (due to g via f and e)

int a = foo ();
int b = bar ();	// Explicitly marked
int c = baz ();	// Implicitly marked (due to d)
int *d = &c;	// Explicitly marked
int e = qux ();	// Implicitly marked (due to g via f)
int f = e + 1;	// Implicitly marked (due to g)
int *g = &f;	// Explicitly marked

#pragma omp declare target to(b, d, g)

// { dg-final { scan-tree-dump-not "__attribute__\\\(\\\(omp declare target\\\)\\\)\\\nint foo \\\(\\\)" "gimple" } }
// { dg-final { scan-tree-dump "__attribute__\\\(\\\(omp declare target\\\)\\\)\\\nint bar \\\(\\\)" "gimple" } }
// { dg-final { scan-tree-dump "__attribute__\\\(\\\(omp declare target\\\)\\\)\\\nint baz \\\(\\\)" "gimple" } }
// { dg-final { scan-tree-dump "__attribute__\\\(\\\(omp declare target\\\)\\\)\\\nint qux \\\(\\\)" "gimple" } }

// Check that 'a' doesn't appear in '.offload_var_table'.
// { dg-final { scan-assembler-not {\.offload_var_table:\n(\s+\.[0-9a-z]+\s+\w+\n)*\s+\.[0-9a-z]+\s+a\n} { target { offloading_enabled } } } }
// Check that 'b' etc. do appear in '.offload_var_table'.
// { dg-final { scan-assembler {\.offload_var_table:\n(\s+\.[0-9a-z]+\s+\w+\n)*\s+\.[0-9a-z]+\s+b\n} { target { offloading_enabled } } } }
// { dg-final { scan-assembler {\.offload_var_table:\n(\s+\.[0-9a-z]+\s+\w+\n)*\s+\.[0-9a-z]+\s+c\n} { target { offloading_enabled } } } }
// { dg-final { scan-assembler {\.offload_var_table:\n(\s+\.[0-9a-z]+\s+\w+\n)*\s+\.[0-9a-z]+\s+d\n} { target { offloading_enabled } } } }
// { dg-final { scan-assembler {\.offload_var_table:\n(\s+\.[0-9a-z]+\s+\w+\n)*\s+\.[0-9a-z]+\s+e\n} { target { offloading_enabled } } } }
// { dg-final { scan-assembler {\.offload_var_table:\n(\s+\.[0-9a-z]+\s+\w+\n)*\s+\.[0-9a-z]+\s+f\n} { target { offloading_enabled } } } }
// { dg-final { scan-assembler {\.offload_var_table:\n(\s+\.[0-9a-z]+\s+\w+\n)*\s+\.[0-9a-z]+\s+g\n} { target { offloading_enabled } } } }
