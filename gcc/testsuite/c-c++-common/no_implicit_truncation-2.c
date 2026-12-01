/* Test bad uses of no_implicit_truncation attribute.  */
/* { dg-do compile } */
/* { dg-options "" { target c } } */
/* { dg-options "-std=c++23" { target c++ } } */

#include <stddef.h>

double d __attribute__ ((no_implicit_truncation)); /* { dg-warning "non-integer" } */
struct s { int a; };
struct s __attribute__ ((no_implicit_truncation)) x; /* { dg-warning "non-integer" } */
union u { int a; };
union u __attribute__ ((no_implicit_truncation)) y; /* { dg-warning "non-integer" } */
nullptr_t __attribute__ ((no_implicit_truncation)) n; /* { dg-warning "non-integer" } */
typedef void *p __attribute__ ((no_implicit_truncation)); /* { dg-warning "non-integer" } */
typedef void v __attribute__ ((no_implicit_truncation)); /* { dg-warning "non-integer" } */
typedef int f () __attribute__ ((no_implicit_truncation)); /* { dg-warning "non-integer" } */
typedef bool __attribute__ ((no_implicit_truncation)) b; /* { dg-warning "promotes" } */
typedef char __attribute__ ((no_implicit_truncation)) c; /* { dg-warning "promotes" } */
typedef short __attribute__ ((no_implicit_truncation)) sh; /* { dg-warning "promotes" } */
typedef unsigned short __attribute__ ((no_implicit_truncation)) ush; /* { dg-warning "promotes" } */
enum e1 { X };
typedef enum e1 __attribute__ ((no_implicit_truncation)) e1t; /* { dg-warning "enum" } */
enum e2 : long long;
typedef enum e2 __attribute__ ((no_implicit_truncation)) e2t; /* { dg-warning "enum" } */
