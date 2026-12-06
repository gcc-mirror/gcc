/* { dg-do compile } */
/* { dg-options "-std=c23" } */

struct T { [[gnu::hardbool(0)]] char a; };

void f() {

	struct T { [[gnu::hardbool(0)]] char a; };
}


