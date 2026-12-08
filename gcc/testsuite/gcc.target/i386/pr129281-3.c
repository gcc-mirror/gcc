/* PR target/129281 */
/* { dg-do compile { target { *-*-linux* && { ! ia32 } } } } */
/* { dg-options "-O2" } */

/* The bit-field is narrower than its type, so it has always been
   classified as INTEGER, there is no ABI change and no note.  */

#pragma pack(push, 2)
struct P { int x : 31; };
#pragma pack(pop)
struct S { char c; struct P p; };

char f (struct S s) { return s.c; } /* { dg-bogus "the ABI of passing" } */
