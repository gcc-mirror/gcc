/* { dg-options "-O3 -fno-early-inlining -fprofile-partial-training -w -fdump-ipa-cp-details -fdump-ipa-inline-details" } */

#include <stdlib.h>
#include <string.h>

extern volatile int sink;

__attribute__((no_profile_instrument_function))
static char *
concat_str (const char *s1, const char *s2, const char *s3, const char *s4)
{
  size_t len = 1;
  if (s1) len += strlen (s1);
  if (s2) len += strlen (s2);
  if (s3) len += strlen (s3);
  if (s4) len += strlen (s4);
  char *buf = (char *) malloc (len);
  if (!buf)
    abort ();
  if (s1)
    strcpy (buf, s1);
  else
    buf[0] = '\0';
  if (s2)
    strcat (buf, s2);
  if (s3)
    strcat (buf, s3);
  if (s4)
    strcat (buf, s4);
  return buf;
}

/* Uninstrumented with -fno-guess-branch-probability: leaves its BB/edge
   counts uninitialized, so when inlined into hot_caller (which has an IPA
   profile), the inline clone of concat_str.constprop.0 inside hot_caller has
   an uninitialized count while its inlined_to caller has an IPA count.  */
__attribute__((no_profile_instrument_function,
	       optimize("no-guess-branch-probability")))
static void
mid_uninit (const char *a, const char *b)
{
  char *r = concat_str (a, "::", b, 0);
  sink += r[0];
  free (r);
}

__attribute__((noinline, optimize("no-guess-branch-probability")))
static void
hot_caller (const char *a, const char *b)
{
  mid_uninit (a, b);
}

__attribute__((noinline))
static void
hot_caller2 (const char *a, const char *b)
{
  char *r = concat_str (a, "::", b, 0);
  sink += r[0];
  free (r);
}

/* Externally visible and uninstrumented: keeps concat_str.constprop.0 alive
   offline with a local (estimated locally) profile, while hot_caller holds
   an inline clone of it in orig->clones with an uninitialized count.  */
__attribute__((no_profile_instrument_function, noinline, optimize("Os")))
void
unprof_caller (const char *a, const char *b)
{
  char *r = concat_str (a, "::", b, 0);
  sink += r[0];
  free (r);
}

__attribute__((noinline))
static void
other_caller (const char *a, const char *b, const char *c, const char *d)
{
  char *r = concat_str (a, b, c, d);
  sink += r[0];
  free (r);
}

volatile int sink;

int
main (int argc, char **argv)
{
  const char *a = argc > 1 ? argv[1] : "foo";
  const char *b = argc > 2 ? argv[2] : "bar";
  for (int i = 0; i < 1000; i++)
    {
      hot_caller (a, b);
      hot_caller2 (a, b);
    }
  if (argc > 10)
    {
      unprof_caller (a, b);
      other_caller (a, b, a, b);
    }
  return 0;
}
