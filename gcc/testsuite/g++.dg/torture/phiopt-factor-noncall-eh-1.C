// { dg-do run { target { { *-*-linux* *-*-gnu* } && { mmap && signal } } } }
// { dg-additional-options "-fnon-call-exceptions -ftrapv" }

#include <signal.h>
#include <stdio.h>
#include <stdlib.h>
#include <exception>

static void sigfpe_handler (int) { throw 1; }
static void my_terminate () { printf ("TERMINATE\n"); exit (0); }

volatile int zero = 0;

__attribute__((noipa)) void maythrow (void)
{
    if (zero) throw 2;
}

__attribute__((noipa))
long divsel (int c, long a, long b)
  noexcept
{
  long x;
  if (c)
    x = -a;
  else
    x = -b;
  return x;
}

int main (void)
{
  std::set_terminate (my_terminate);
  struct sigaction sa;
  sa.sa_handler = sigfpe_handler;
  sigemptyset (&sa.sa_mask);
  sa.sa_flags = SA_NODEFER;
  sigaction (SIGFPE, &sa, NULL);
  sigaction (SIGABRT, &sa, NULL);

  try
    {
      maythrow ();
      long t = 1ull<<(sizeof(long)*8 - 1);
      int r = divsel (1, t,  t);
      printf ("NO TRAP r=%d\n", r);
      __builtin_exit(1);
      __builtin_abort ();
    }
  catch (int)
    {
      printf ("ESCAPED noexcept, caught in main\n");
      __builtin_exit(1);
      __builtin_abort ();
    }
  return 0;
}
