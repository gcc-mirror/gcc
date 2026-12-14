// P3666R5 - Bit-precise integers
// { dg-do compile { target c++11 } }
// { dg-options "-Wno-c++29-extensions" }
// { dg-require-effective-target bitint }

using size_t = decltype (sizeof 0);
template <class, class>
struct same_type { static constexpr bool value = false; };
template <class T>
struct same_type <T, T> { static constexpr bool value = true; };
template <class>
struct is_bitint { static constexpr bool value = false; };
template <size_t N>
struct is_bitint <_BitInt (N)> { static constexpr bool value = true; };
template <size_t N>
struct is_bitint <unsigned _BitInt (N)> { static constexpr bool value = true; };

enum A { A0 = 0wb, A1 = 1wb, A2 = same_type <decltype (A1), _BitInt(2)>::value + 2wb - 1wb,
	 A3 = 3wb, A4, A5 = (5wb + same_type <decltype (A4), _BitInt(3)>::value
			     + same_type <decltype (A4), _BitInt(4)>::value
			     + is_bitint <decltype (A4)>::value
			     + same_type <decltype (A4), unsigned _BitInt(3)>::value),
	 A6 = 6wb, A7, A8 = 8wb - 1 + same_type <decltype (A7), _BitInt(4)>::value } a;
constexpr int intprec = __SIZEOF_INT__ * __CHAR_BIT__;
constexpr int longprec = __SIZEOF_LONG__ * __CHAR_BIT__;
enum B { B0 = 0, B1 = _BitInt (intprec + 1) (1) << (intprec - 1) } b;
enum C { C0 = -1wb, C1 = _BitInt (intprec + 1) (1) << (intprec - 1) } c;
enum D { D0 = 0, D1 = _BitInt (longprec + 1) (1) << (longprec - 1) } d;
enum E : _BitInt(5) { E0 = 0wb, E1 = 15wb, E2 = _BitInt (46) (2),
		      E3 = same_type <decltype (E2), _BitInt(5)>::value,
		      E4 = -15wb - 1 } e;
enum F { F0 = E0, F1 = same_type <decltype (F0), _BitInt(5)>::value };
static_assert (same_type <decltype (+a), int>::value, "");
static_assert (same_type <decltype (a), A>::value, "");
static_assert (!same_type <decltype (A0), _BitInt (1)>::value, "");
static_assert (!same_type <decltype (A0), _BitInt (2)>::value, "");
static_assert (!is_bitint <decltype (A0)>::value, "");
static_assert (!is_bitint <decltype (+A0)>::value, "");
static_assert (A2 == 2, "");
static_assert (A5 == 5, "");
static_assert (A8 == 8, "");
static_assert (same_type <decltype (+b), unsigned>::value, "");
#if __SIZEOF_INT__ == __SIZEOF_LONG__
static_assert (same_type <decltype (+c), long long>::value, "");
static_assert (same_type <decltype (+d), unsigned>::value, "");
#else
static_assert (same_type <decltype (+c), long>::value, "");
static_assert (same_type <decltype (+d), unsigned long>::value, "");
#endif
static_assert (same_type <decltype (+e), _BitInt(5)>::value, "");
static_assert (E3 == 1, "");
#if 0 // FIXME - CWG1765 unimplemented
static_assert (F1 == 1, "");
#endif
