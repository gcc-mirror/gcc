/* PR target/129281 */
/* { dg-do compile { target { *-*-linux* && { ! ia32 } } } } */
/* { dg-options "-O2" } */

/* The union is aligned in S, so S is passed in %rdi before and after
   classifying its bit-field as such, there is no ABI change and no
   note.  */

union U { int x : 31; };
struct S { char c; union U u; };

char f (struct S s) { return s.c; } /* { dg-bogus "the ABI of passing" } */
