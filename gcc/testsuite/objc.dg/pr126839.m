/* { dg-do run { target static } } */
/* { dg-skip-if "" { *-*-* } { "-fnext-runtime" } { "" } } */
/* { dg-additional-options "-static" } */

/* Check that a trivial class lookup works for a statically linked program.  */

#include <objc/Object.h>
#include <objc/runtime.h>
#include <stdlib.h>

@interface PR126839 : Object
@end

@implementation PR126839
@end

int
main (void)
{
  Class cls = objc_getClass ("PR126839");
  Class root = objc_getClass ("Object");
  if (!cls || !root || class_getSuperclass (cls) != root)
    abort ();
  return 0;
}
