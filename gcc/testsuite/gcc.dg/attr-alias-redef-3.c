/* { dg-do compile } */
/* { dg-require-alias "" } */
/* { dg-require-weak "" } */
/* { dg-options "-std=c23 -Wredundant-decls" } */

thread_local int t = 7;

thread_local int v1;					/* { dg-message "previous definition" } */
extern thread_local int v1 __attribute__ ((alias ("t")));	/* { dg-error "redefinition of 'v1'" } */

extern thread_local int v2 __attribute__ ((alias ("t")));	/* { dg-message "previous definition" } */
thread_local int v2;					/* { dg-error "redefinition of 'v2'" } */

static thread_local int v3;				/* { dg-message "previous definition" } */
static thread_local int v3 __attribute__ ((weakref ("t")));	/* { dg-error "redefinition of 'v3'" } */

static thread_local int v4 __attribute__ ((alias ("t")));	/* { dg-message "previous definition" } */
static thread_local int v4;				/* { dg-error "redefinition of 'v4'" } */

thread_local int v5;					/* { dg-message "previous definition" } */
extern thread_local int v5;				/* { dg-warning "redundant redeclaration of 'v5'" } */
thread_local int v5 = 3;				/* { dg-error "redefinition of 'v5'" } */

extern thread_local int v6;
thread_local int v6;

extern thread_local int v7;
extern thread_local int v7 __attribute__ ((alias ("t")));

thread_local int v8;					/* { dg-message "previous definition" } */
extern thread_local int v8 = 1;				/* { dg-error "redefinition of 'v8'" } */
/* { dg-warning "initialized and declared 'extern'" "" { target *-*-* } .-1 } */

static thread_local int v9;				/* { dg-message "previous definition" } */
extern thread_local int v9 = 1;				/* { dg-error "redefinition of 'v9'" } */
/* { dg-warning "initialized and declared 'extern'" "" { target *-*-* } .-1 } */
