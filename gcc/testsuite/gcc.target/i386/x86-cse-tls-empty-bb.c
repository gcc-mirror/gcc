/* { dg-do compile { target { ! ia32 } } } */
/* { dg-require-effective-target fpic } */
/* { dg-require-effective-target tls_native } */
/* { dg-options "-O1 -fPIC -mtls-dialect=gnu" } */

/* Deleting OG leaves only NOTE_INSN_DELETED_LABEL in the entry block.  */

__thread int t;
static volatile int vv;

void
f (void)
{
 og:
  for (;;)
    if (vv)
      asm volatile ("" :: "r" (&t));
    else
      asm volatile ("" :: "r" (&t));
}

/* { dg-final { scan-assembler-times "call\[^\n\]*__tls_get_addr" 1 } } */
