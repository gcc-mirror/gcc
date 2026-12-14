// P3666R5 - Bit-precise integers
// { dg-do compile { target c++11 } }
// { dg-options "-Wno-c++29-extensions" }
// { dg-require-effective-target bitint }

void
foo (_Complex int ci, _Complex long long cl)
{
  _BitInt(__SIZEOF_INT__ * __CHAR_BIT__ + 1) bi = 0wb;
  ci + bi;			/* { dg-message "unsupported" } */
  bi + ci;			/* { dg-message "unsupported" } */
#if __BITINT_MAXWIDTH__ >= 575
  _BitInt(575) bw = 0wb;
  cl + bw;			/* { dg-message "unsupported" "" { target bitint575 } } */
  bw + cl;			/* { dg-message "unsupported" "" { target bitint575 } } */
#endif
}
