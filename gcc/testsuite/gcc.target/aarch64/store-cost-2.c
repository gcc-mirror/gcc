/* { dg-do compile } */
/* { dg-options "-O2 -dp" } */

/* A store is at least one instruction.  A zero insn cost means that the
   cost is unknown.  */

typedef int v4si __attribute__ ((vector_size (16)));

void s1 (int *p, int x) { *p = x; }
void s2 (int *p) { *p = 0; }
void s3 (char *p, int x) { *p = x; }
void s4 (long *p, long i, long x) { p[i] = x; }
void s5 (double *p, double x) { p[3] = x; }
void s6 (v4si *p, v4si x) { *p = x; }

__attribute__ ((optimize ("Os"))) void s7 (int *p, int x) { *p = x; }
__attribute__ ((optimize ("Os"))) void s8 (double *p, double x) { *p = x; }
__attribute__ ((optimize ("Os"))) void s9 (v4si *p, v4si x) { *p = x; }

/* { dg-final { scan-assembler-times {\tstrb?\t[^\n]*\[c=[0-9]+ } 9 } } */
/* { dg-final { scan-assembler-not {\tstrb?\t[^\n]*\[c=0 } } } */
