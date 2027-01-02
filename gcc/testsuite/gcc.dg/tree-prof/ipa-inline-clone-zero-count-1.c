/* { dg-options "-O3 -fno-early-inlining -fno-partial-inlining -fno-guess-branch-probability -fprofile-correction --param max-inline-insns-auto=100 --param unlikely-bb-count-fraction=0" } */

#include <setjmp.h>
#ifdef _PROFILE_GENERATE
extern void __gcov_reset (void);
#endif

extern volatile int sink;
extern volatile int v_do_b;
extern volatile int v_jump;
static jmp_buf jb;

__attribute__((noinline, no_profile_instrument_function))
static void
reset_hook (void)
{
#ifdef _PROFILE_GENERATE
  __gcov_reset ();
#else
  asm ("");
#endif
}

__attribute__((noinline, no_profile_instrument_function))
static void
jump_hook (void)
{
  longjmp (jb, 1);
}

__attribute__((noipa, pure, no_profile_instrument_function))
static int
maybe_jump (void)
{
  if (v_jump)
    longjmp (jb, 1);
  return 1;
}

__attribute__((noinline))
static void
leaf (void)
{
  sink++;
}

static void (*volatile fp) (void) = leaf;

static inline void
callee_b (int n)
{
  for (int i = 0; i <= n; i++)
    {
      if (i == 0)
	reset_hook ();
      else if (i == n)
	jump_hook ();
      else
	{
	  leaf ();
	  fp ();
	}
    }
}

static void
mid_a (int n)
{
  if (v_do_b)
    {
      sink += maybe_jump ();
      callee_b (n);
    }
  sink += n;
  sink += n + 1;
  sink += n + 2;
  sink += n + 3;
  sink += n + 4;
  sink += n + 5;
  sink += n + 6;
  sink += n + 7;
}

__attribute__((noinline))
static void
caller_x (int n)
{
  mid_a (n);
}

__attribute__((noinline, optimize("Os")))
void
caller_y1 (int n)
{
  mid_a (n);
}

__attribute__((noinline, optimize("Os")))
void
caller_y2 (int n)
{
  mid_a (n);
}

volatile int sink;
volatile int v_do_b;
volatile int v_jump;

int
main (int argc, char **argv)
{
  if (setjmp (jb) == 0)
    {
      v_do_b = 1;
      v_jump = 0;
      caller_x (21);
    }
  v_do_b = 1;
  v_jump = 1;
  for (int i = 0; i < 10; i++)
    if (setjmp (jb) == 0)
      caller_x (i);
  v_do_b = 0;
  v_jump = 0;
  for (int i = 0; i < 10; i++)
    caller_x (i);
  if (argc > 10)
    {
      caller_y1 (argc);
      caller_y2 (argc);
    }
  return 0;
}
