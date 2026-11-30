/* { dg-do compile } */
/* { dg-require-alias "" } */
/* { dg-require-weak "" } */

int t = 7;

static int v1 __attribute__ ((weakref ("t")));	/* { dg-message "previous definition" } */
static int v1 = 3;				/* { dg-error "redefinition of 'v1'" } */

static int v2 __attribute__ ((alias ("t")));	/* { dg-message "previous definition" } */
static int v2 = 3;				/* { dg-error "redefinition of 'v2'" } */

extern int v3 __attribute__ ((alias ("t")));	/* { dg-message "previous definition" } */
int v3 = 3;					/* { dg-error "redefinition of 'v3'" } */

int v4 = 3;					/* { dg-message "previous definition" } */
extern int v4 __attribute__ ((alias ("t")));	/* { dg-error "redefinition of 'v4'" } */

static int v5 = 3;				/* { dg-message "previous definition" } */
static int v5 __attribute__ ((weakref ("t")));	/* { dg-error "redefinition of 'v5'" } */

extern int v6 __attribute__ ((alias ("t")));	/* { dg-message "previous definition" } */
extern int v6 __attribute__ ((alias ("t")));	/* { dg-error "redefinition of 'v6'" } */

extern int v7 __attribute__ ((alias ("t")));	/* { dg-message "previous definition" } */
extern int v7;
int v7 = 3;					/* { dg-error "redefinition of 'v7'" } */

static int v8 __attribute__ ((weakref ("t")));	/* { dg-message "previous definition" } */
static int v8;
static int v8;
static int v8 = 3;				/* { dg-error "redefinition of 'v8'" } */

extern int v9;
extern int v9 __attribute__ ((alias ("t")));	/* { dg-message "previous definition" } */
extern int v9;
int v9 = 3;					/* { dg-error "redefinition of 'v9'" } */

extern int v10 __attribute__ ((alias ("t")));	/* { dg-message "previous definition" } */
int v10;
int v10 = 3;					/* { dg-error "redefinition of 'v10'" } */

int v11 = 3;					/* { dg-message "previous definition" } */
extern int v11;
extern int v11 __attribute__ ((alias ("t")));	/* { dg-error "redefinition of 'v11'" } */

extern int v12 __attribute__ ((alias ("t")));	/* { dg-message "previous definition" } */
extern long v12;				/* { dg-error "conflicting types for 'v12'" } */

#pragma weak v13 = t
extern int v13;					/* { dg-message "previous definition" } */
extern int v13 __attribute__ ((alias ("t")));	/* { dg-error "redefinition of 'v13'" } */
