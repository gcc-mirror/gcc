/* PR diagnostics/124240 */
/* { dg-do compile } */
/* { dg-additional-options "-Wall -Werror -Wno-error=unused-variable -Wno-unused-variable" } */
#pragma GCC diagnostic push
#pragma GCC diagnostic error "-Wunused-variable"
#pragma GCC diagnostic pop
static int i = 1; /* { dg-bogus "-Wunused" } */
