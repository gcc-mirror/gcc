/* PR target/129634 */
/* { dg-do compile } */
/* { dg-options "-Oz -masm=att" } */
/* { dg-final { scan-assembler-not "\tand\[wlq\]\t" } } */
/* { dg-final { scan-assembler-not "\tor\[wlq\]\t" } } */

/* A store to a volatile object must not read the object, so -Oz
   must not use the shorter "and $0,mem" and "or $-1,mem" forms.  */

volatile int vint;
volatile short vshort;
volatile long vlong;

void zero_int (void) { vint = 0; }
void ones_int (void) { vint = -1; }
void zero_short (void) { vshort = 0; }
void ones_short (void) { vshort = -1; }
void zero_long (void) { vlong = 0; }
void ones_long (void) { vlong = -1; }
