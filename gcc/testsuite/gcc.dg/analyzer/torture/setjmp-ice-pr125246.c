/* Regression test for ICE due to overzealous assert
   in supergraph-simplify.cc (PR analyzer/125246).  */

#include "../test-setjmp.h"

jmp_buf buf;
void g (void);

void
f (void)
{
  __builtin_setjmp (buf);
  g ();
}
