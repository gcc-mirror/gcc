/* PR target/102024 */
/* { dg-do compile { target { *-*-linux* && { ! ia32 } } } } */
/* { dg-options "-O2" } */

/* The union was passed in %eax because of its int member, with or
   without the zero-width bit-field, so there is no ABI change, hence no
   note.  */

union U { int i; int : 0; };

union U f (int v) { union U u = { v }; return u; }

/* { dg-bogus "the ABI of passing" "" { target *-*-* } 0 } */
