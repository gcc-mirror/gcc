/* PR target/102024 */
/* { dg-do compile { target { *-*-linux* && { ! ia32 } } } } */
/* { dg-options "-O2" } */

/* The struct is passed in %edi with or without the zero-width bit-field.
   The classifications differ only in the partial class INTEGERSI, so there
   is no ABI change, hence no note.  */

struct S { char c; int : 0; };

char f (struct S s) { return s.c; }

/* { dg-bogus "the ABI of passing" "" { target *-*-* } 0 } */
