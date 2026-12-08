/* PR target/129281 */
/* { dg-do compile { target { *-*-linux* && { ! ia32 } } } } */
/* { dg-options "-O2" } */

/* The member u is misaligned, so S is passed in memory, as in GCC 16.
   There is no ABI change and no note.  */

union U { int x : 31; };
struct __attribute__((packed)) S { char c; union U u; };

char f (struct S s) { return s.c; } /* { dg-bogus "the ABI of passing" } */

/* { dg-final { scan-assembler "\\(%\[er\]sp\\)" } } */
