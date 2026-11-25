/* { dg-do compile { target { ! { nvptx*-*-* visium-*-* } } } } */
/* { dg-additional-options "-fno-pie" { target sparc*-*-* } } */

void
 __attribute__((patchable_function_entry(0,5)))
foo1 (void) {
} /* { dg-warning "patchable function entry 5 exceeds size 0" } */

void
 __attribute__((patchable_function_entry(2,5)))
foo2 (void) {
} /* { dg-warning "patchable function entry 5 exceeds size 2" } */

void
 __attribute__((patchable_function_entry(0)))
foo3 (void) {
}
