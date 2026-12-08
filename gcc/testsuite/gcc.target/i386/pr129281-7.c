/* PR target/129281 */
/* { dg-do compile { target { *-*-linux* && { ! ia32 } } } } */
/* { dg-options "-O2" } */

/* The member p is misaligned, so S is passed in memory, as in GCC 16,
   where the full-width bit-field x was found misaligned.  There is no
   ABI change and no note.  */

struct P { int x : 32; };
struct __attribute__((packed)) S { char c; struct P p; };

char f (struct S s) { return s.c; } /* { dg-bogus "the ABI of passing" } */

/* { dg-final { scan-assembler "\\(%\[er\]sp\\)" } } */
