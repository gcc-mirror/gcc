/* PR c/128922 */
/* { dg-do compile } */
/* { dg-options "" } */
/* { dg-require-named-sections "" } */

int
f (int x)
{
  int g (void) { return x; }
  auto int g (void) __attribute__ ((section (".pr128922_f")));
  return g ();
}

int
h (int x)
{
  int g (void) { return x; }
  auto int g (void) __asm__ ("pr128922_h");
  return g ();
}

int
k (void)
{
  int g (void) { return 1; }
  auto int g (void) __asm__ ("pr128922_k");
  return g ();
}

int
m (int x)
{
  auto int g (void);
  auto int g (void) __attribute__ ((section (".pr128922_m")));
  int g (void) { return x; }
  return g ();
}

static inline int s1 (void);
static int s1 (void) __attribute__ ((section (".pr128922_s1")));
static inline int s1 (void) { return 1; }

static int s2 (void);
static inline int s2 (void) __attribute__ ((section (".pr128922_s2")));
static int s2 (void) { return 2; }

int
n (void)
{
  return s1 () + s2 ();
}

/* { dg-final { scan-assembler {\.pr128922_f} } } */
/* { dg-final { scan-assembler "pr128922_h" } } */
/* { dg-final { scan-assembler "pr128922_k" } } */
/* { dg-final { scan-assembler {\.pr128922_m} } } */
/* { dg-final { scan-assembler {\.pr128922_s1} } } */
/* { dg-final { scan-assembler {\.pr128922_s2} } } */
