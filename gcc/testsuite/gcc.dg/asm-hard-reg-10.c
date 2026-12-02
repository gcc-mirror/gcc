/* { dg-do compile { target aarch64*-*-* s390x-*-* x86_64-*-* } } */
/* { dg-options "-fdump-tree-gimple" } */
/* { dg-final { scan-tree-dump-times "\\(\"# out1\" : \"=\\\{5\\\}\" a\\)" 1 "gimple" } } */
/* { dg-final { scan-tree-dump-times "\\(\"# out2\" : \"=r,\\\{5\\\}\" a\\)" 1 "gimple" } } */
/* { dg-final { scan-tree-dump-times "\\(\"# inout1\" : \"=\\\{5\\\}\" a : \"0\" a\\)" 1 "gimple" } } */
/* { dg-final { scan-tree-dump-times "\\(\"# inout2\" : \"=r,\\\{5\\\}\" a : \"0,0\" a\\)" 1 "gimple" } } */

/* Hard register constraints are not single character constraints which means
   when canonicalizing constraints by moving '=' or '+' to the front we have to
   take that into account.  */

void
test (int a)
{
  __asm__ ("# out1" : "{5}=" (a)); /* { dg-warning "is not at the beginning" } */
  __asm__ ("# out2" : "r,{5}=" (a)); /* { dg-warning "is not at the beginning" } */

  __asm__ ("# inout1" : "{5}+" (a)); /* { dg-warning "is not at the beginning" } */
  __asm__ ("# inout2" : "r,{5}+" (a)); /* { dg-warning "is not at the beginning" } */
}
