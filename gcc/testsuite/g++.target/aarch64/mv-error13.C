/* { dg-do compile } */
/* { dg-require-ifunc "" } */
/* { dg-options "-O0" } */

__attribute__ ((target_version ("sve;default"))) int
foo1 () { return 1; } /* { dg-error "invalid feature modifier .default. of value .sve;default. in .target_version. attribute" } */

__attribute__ ((target_version ("sve;"))) int
foo2 () { return 1; } /* { dg-error "invalid feature modifier .. of value .sve;. in .target_version. attribute" } */

__attribute__ ((target_version ("sve2+sve2"))) int
foo3 () { return 1; } /* { dg-error "duplicate feature modifier .sve2. of value .sve2.sve2. in .target_version. attribute" } */

__attribute__ ((target_version ("rdm+rdma"))) int
foo4 () { return 1; } /* { dg-error "duplicate feature modifier .rdma. of value .rdm.rdma. in .target_version. attribute" } */
