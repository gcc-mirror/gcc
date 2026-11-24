/* PR tree-optimization/128919 */
/* { dg-do run } */
/* { dg-options "-O2" } */

struct S { char a[4]; char b[4]; };

__attribute__((noipa)) int
f (int c, const char *s)
{
  struct S x;
  if (__builtin_strlen (s) > 7)
    return 0;
  __builtin_strcpy ((char *) &x, s);
  const char *p = c ? (char *) &x : "xy";
  return __builtin_strncmp (p, "abcdefgh", 6) == 0;
}

struct S3 { char a[4]; char b[4]; char c[4]; };

/* The address of the second member computed from the address of the struct
   does not identify the member either.  */

__attribute__((noipa)) int
g (int c, const char *s)
{
  struct S3 x;
  if (__builtin_strlen (s) > 7)
    return 0;
  __builtin_strcpy ((char *) &x + 4, s);
  const char *p = c ? (char *) &x + 4 : "xy";
  return __builtin_strncmp (p, "abcdefgh", 6) == 0;
}

/* The address of the second member through a char pointer variable.  */

__attribute__((noipa)) int
h (int c, const char *s)
{
  struct S3 x;
  if (__builtin_strlen (s) > 7)
    return 0;
  char *q = (char *) &x;
  __builtin_strcpy (q + 4, s);
  const char *p = c ? q + 4 : "xy";
  return __builtin_strncmp (p, "abcdefgh", 6) == 0;
}

union U { struct S x; };

/* The address of a struct that is a member of a union.  */

__attribute__((noipa)) int
i (int c, const char *s)
{
  union U u;
  if (__builtin_strlen (s) > 7)
    return 0;
  __builtin_strcpy ((char *) &u.x, s);
  const char *p = c ? (char *) &u.x : "xy";
  return __builtin_strncmp (p, "abcdefgh", 6) == 0;
}

/* A string through the whole struct after a string was written to its
   first member.  */

__attribute__((noipa)) int
j (int c, const char *s)
{
  struct S x;
  if (__builtin_strlen (s) > 7)
    return 0;
  __builtin_strcpy (x.a, "12");
  __builtin_strcpy ((char *) &x, s);
  const char *p = c ? (char *) &x : "xy";
  return __builtin_strncmp (p, "abcdefgh", 6) == 0;
}

int
main ()
{
  if (!f (1, "abcdefg") || f (0, "abcdefg"))
    __builtin_abort ();
  if (!g (1, "abcdefg") || g (0, "abcdefg"))
    __builtin_abort ();
  if (!h (1, "abcdefg") || h (0, "abcdefg"))
    __builtin_abort ();
  if (!i (1, "abcdefg") || i (0, "abcdefg"))
    __builtin_abort ();
  if (!j (1, "abcdefg") || j (0, "abcdefg"))
    __builtin_abort ();
  return 0;
}
