// P3666R5 - Bit-precise integers
// { dg-do compile { target c++11 } }
// { dg-options "-Wno-c++29-extensions" }
// { dg-require-effective-target bitint }

template <class, class>
struct same_type { static constexpr bool value = false; };
template <class T>
struct same_type <T, T> { static constexpr bool value = true; };

#define expr_has_type(e, t) same_type <decltype (e), t>::value

void
foo (_Complex int ci, _Complex long long cl)
{
  _BitInt(__SIZEOF_INT__ * __CHAR_BIT__ - 1) bi = 0wb;
  _BitInt(__SIZEOF_LONG_LONG__ * __CHAR_BIT__ - 1) bl = 0wb;
  static_assert (expr_has_type (ci + bi, _Complex int), "");
  static_assert (expr_has_type (cl + bl, _Complex long long), "");
  static_assert (expr_has_type (bi + ci, _Complex int), "");
  static_assert (expr_has_type (bl + cl, _Complex long long), "");
}
