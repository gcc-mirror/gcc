/* { dg-do compile } */
/* { dg-require-ifunc "" } */
/* { dg-options "-O0" } */

__attribute__ ((target_clones ("default", "sve;default", "sve2+sve2")))
int foo () { /* { dg-warning "invalid feature modifier .default. in version .sve;default. for .target_clones. attribute" } */
  /* { dg-warning "duplicate feature modifier .sve2. in version .sve2.sve2. for .target_clones. attribute" "" { target *-*-* } .-1 } */
  return 1;
}
