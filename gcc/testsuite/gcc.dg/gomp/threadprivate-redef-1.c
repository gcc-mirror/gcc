/* { dg-do compile } */
/* { dg-require-alias "" } */
/* { dg-options "-fopenmp -std=c23" } */

int t = 7;

int a;
#pragma omp threadprivate (a)
int a = 1;

static int b;
#pragma omp threadprivate (b)
static int b = 1;

thread_local int c;		/* { dg-message "previous definition" } */
#pragma omp threadprivate (c)
thread_local int c;		/* { dg-error "redefinition of 'c'" } */

thread_local int d;		/* { dg-message "previous definition" } */
#pragma omp threadprivate (d)
thread_local int d = 1;		/* { dg-error "redefinition of 'd'" } */

thread_local int e;		/* { dg-message "previous definition" } */
#pragma omp threadprivate (e)
int e = 1;			/* { dg-error "redefinition of 'e'" } */

thread_local int f;		/* { dg-message "previous definition" } */
#pragma omp threadprivate (f)
extern int f __attribute__ ((alias ("t"))); /* { dg-error "redefinition of 'f'" } */

static thread_local int g;	/* { dg-message "previous definition" } */
#pragma omp threadprivate (g)
static int g = 1;		/* { dg-error "redefinition of 'g'" } */

thread_local int h;		/* { dg-message "previous definition" } */
#pragma omp threadprivate (h)
extern int h;
int h;
float h;			/* { dg-error "conflicting types for 'h'" } */

int i;
#pragma omp threadprivate (i)
thread_local int i = 1;

int j;
#pragma omp threadprivate (j)
extern thread_local int j __attribute__ ((alias ("t")));

int k;
#pragma omp threadprivate (k)
thread_local int k;		/* { dg-message "previous definition" } */
int k = 1;			/* { dg-error "redefinition of 'k'" } */

extern int l;
#pragma omp threadprivate (l)
thread_local int l;		/* { dg-message "previous definition" } */
int l = 1;			/* { dg-error "redefinition of 'l'" } */

extern thread_local int m;
#pragma omp threadprivate (m)
int m;
int m = 1;
