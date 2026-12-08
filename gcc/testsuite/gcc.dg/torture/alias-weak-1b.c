/* { dg-do compile } */
/* { dg-require-alias "" } */
/* { dg-require-weak-override "" } */

struct S { long a, b; };

long w1 = 0, w2 = 0, w4 = 5, w5 = 0, w6 = 0;
struct S w3 = { 0, 0 };
