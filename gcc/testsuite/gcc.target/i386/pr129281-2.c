/* PR target/129281 */
/* { dg-do compile { target { *-*-linux* && { ! ia32 } } } } */
/* { dg-options "-O2" } */

/* The bit-field is aligned in S, so S is passed in %rdi before and after
   treating the bit-field as such, there is no ABI change and no note.  */

struct P { int x : 32; };
struct S { char c; struct P p; };

char f (struct S s) { return s.c; } /* { dg-bogus "the ABI of passing" } */
