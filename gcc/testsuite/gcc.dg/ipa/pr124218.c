/* { dg-do run { target arm*-*-eabi* } } */
/* { dg-options "-O1 -fwhole-program" } */

/* PR ipa/124218: ipa-reference must honor memory clobbers in inline asm.  */

int flag;

__attribute__ ((used))
void
asm_set (void)
{
  flag = 1;
}

__attribute__ ((noinline))
static void
clobber_and_set (void)
{
  __asm__ volatile ("bl asm_set" ::: "r0", "r1", "r2", "r3",
		    "ip", "lr", "memory", "cc");
}

__attribute__ ((noinline, optimize ("O0", "-fipa-reference")))
static void
no_summary_clobber_and_set (void)
{
  __asm__ volatile ("bl asm_set" ::: "r0", "r1", "r2", "r3",
		    "ip", "lr", "memory", "cc");
}

int main (void)
{
  flag = 0;
  clobber_and_set ();
  if (!flag)
    __builtin_abort ();

  flag = 0;
  no_summary_clobber_and_set ();
  if (!flag)
    __builtin_abort ();
}
