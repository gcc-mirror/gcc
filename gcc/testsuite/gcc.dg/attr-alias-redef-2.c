/* { dg-do compile } */
/* { dg-require-alias "" } */
/* { dg-require-weak "" } */
/* { dg-options "-Wredundant-decls" } */

int t = 7;

extern int v1;
extern int v1 __attribute__ ((alias ("t")));

static int v2;
int *p2 = &v2;
static int v2 __attribute__ ((alias ("t")));

static int v3;
static int v3 __attribute__ ((weakref ("t")));

int v4;
extern int v4 __attribute__ ((alias ("t")));

extern int v5 __attribute__ ((alias ("t")));	/* { dg-message "previous definition" } */
extern int v5;					/* { dg-warning "redundant redeclaration of 'v5'" } */
void f5 (void) { extern int v5; v5 = 1; }	/* { dg-warning "redundant redeclaration of 'v5'" } */

int *
g (void)
{
  return &v1 + v3 + v4 + v5;
}
