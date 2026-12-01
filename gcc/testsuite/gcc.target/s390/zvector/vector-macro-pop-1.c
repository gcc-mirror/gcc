/* { dg-do compile } */
/* { dg-options "-std=c11 -march=z13" } */

/* __vector is only defined while zvector is enabled.  Popping the target
   options must undefine it again, so that it is no longer accepted as a
   keyword in ISO C mode.  */

#pragma GCC push_options
#pragma GCC target ("zvector")
#ifndef __vector
#error "__vector is not defined while zvector is enabled"
#endif
#pragma GCC pop_options

#ifdef __vector
#error "__vector is still defined after pop_options"
#endif

__vector int y;  /* { dg-error "expected" } */
