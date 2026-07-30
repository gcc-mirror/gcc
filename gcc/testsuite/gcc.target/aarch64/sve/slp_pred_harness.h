/* Test harness shared between tests for vectorization with SVE predication.  */

#define HARNESS(N)                                                             \
  int __attribute__ ((optimize (1))) main (void)                               \
  {                                                                            \
    uint8_t a[N], b[N];                                                        \
    for (unsigned int i = 0; i < N; ++i)                                       \
      {                                                                        \
	a[i] = i * 2 + i % 5;                                                  \
	b[i] = a[i];                                                           \
	asm volatile ("" ::: "memory");                                        \
      }                                                                        \
    f (a);                                                                     \
    for (unsigned int i = 0; i < N; i += 2)                                    \
      {                                                                        \
	b[i]++;                                                                \
	if (a[i] != b[i])                                                      \
	  __builtin_abort ();                                                  \
	if (i + 1 < N)                                                         \
	  {                                                                    \
	    b[i + 1] += 2;                                                     \
	    if (a[i + 1] != b[i + 1])                                          \
	      __builtin_abort ();                                              \
	  }                                                                    \
	asm volatile ("" ::: "memory");                                        \
      }                                                                        \
    return 0;                                                                  \
  }
