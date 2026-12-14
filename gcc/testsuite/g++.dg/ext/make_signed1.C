// { dg-do compile { target c++11 } }

enum E1 : int { E10, E11 };
enum E2 : unsigned char { E20, E21 };
enum E3 : short int { E30, E31 };
enum E4 : long long { E40, E41 };
#ifdef __SIZEOF_INT128__
__extension__ using I128 = __int128;
__extension__ using U128 = unsigned __int128;
__extension__ enum E5 : I128 { E50, E51 };
#endif
using T1 = int;

static_assert (__is_same (__make_signed (const char), const signed char), "");
static_assert (__is_same (__make_signed (volatile signed char), volatile signed char), "");
static_assert (__is_same (__make_signed (unsigned char), signed char), "");
static_assert (__is_same (__make_signed (const signed short), const short), "");
static_assert (__is_same (__make_signed (volatile unsigned short), volatile signed short), "");
static_assert (__is_same (__make_signed (int), signed int), "");
static_assert (__is_same (__make_signed (const unsigned int), const int), "");
static_assert (__is_same (__make_signed (volatile long), volatile signed long), "");
static_assert (__is_same (__make_signed (unsigned long), long), "");
static_assert (__is_same (__make_signed (const signed long long), const long long), "");
static_assert (__is_same (__make_signed (volatile long long unsigned), volatile long long), "");
#ifdef __SIZEOF_INT128__
static_assert (__is_same (__make_signed (const I128), const I128), "");
static_assert (__is_same (__make_signed (const volatile U128), const volatile I128), "");
#endif
#if __SIZEOF_SHORT__ > 1 && __SIZEOF_SHORT__ < __SIZEOF_INT__ \
    && __SIZEOF_INT__ < __SIZEOF_LONG_LONG__
static_assert (__is_same (__make_signed (const E1), const int), "");
static_assert (__is_same (__make_signed (volatile E2), volatile signed char), "");
static_assert (__is_same (__make_signed (E3), short), "");
#if __SIZEOF_LONG__ < __SIZEOF_LONG_LONG__
static_assert (__is_same (__make_signed (const volatile E4), const volatile long long), "");
#else
static_assert (__is_same (__make_signed (const volatile E4), const volatile long), "");
#endif
#if defined(__SIZEOF_INT128__) && __SIZEOF_LONG_LONG__ < __SIZEOF_INT128__
static_assert (__is_same (__make_signed (const E5), const I128), "");
#endif
#if __cpp_char8_t >= 202207L
static_assert (__is_same (__make_signed (volatile char8_t), volatile signed char), "");
#endif
static_assert (sizeof (char16_t) != sizeof (short) || __is_same (__make_signed (char16_t), signed short), "");
static_assert (sizeof (char32_t) != sizeof (int) || __is_same (__make_signed (const volatile char32_t), const volatile int), "");
static_assert (sizeof (wchar_t) != sizeof (short) || __is_same (__make_signed (wchar_t), short), "");
static_assert (sizeof (wchar_t) != sizeof (int) || __is_same (__make_signed (wchar_t), signed int), "");
#endif
static_assert (__is_same (__make_signed (T1), int), "");
