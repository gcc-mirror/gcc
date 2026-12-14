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

static_assert (__is_same (__make_unsigned (const char), const unsigned char), "");
static_assert (__is_same (__make_unsigned (volatile signed char), volatile unsigned char), "");
static_assert (__is_same (__make_unsigned (unsigned char), unsigned char), "");
static_assert (__is_same (__make_unsigned (const signed short), const unsigned short), "");
static_assert (__is_same (__make_unsigned (volatile unsigned short), volatile unsigned short), "");
static_assert (__is_same (__make_unsigned (int), unsigned int), "");
static_assert (__is_same (__make_unsigned (const unsigned int), const unsigned), "");
static_assert (__is_same (__make_unsigned (volatile long), volatile unsigned long), "");
static_assert (__is_same (__make_unsigned (unsigned long), unsigned long), "");
static_assert (__is_same (__make_unsigned (const signed long long), const unsigned long long), "");
static_assert (__is_same (__make_unsigned (volatile long long unsigned), volatile unsigned long long), "");
#ifdef __SIZEOF_INT128__
static_assert (__is_same (__make_unsigned (const I128), const U128), "");
static_assert (__is_same (__make_unsigned (const volatile U128), const volatile U128), "");
#endif
#if __SIZEOF_SHORT__ > 1 && __SIZEOF_SHORT__ < __SIZEOF_INT__ \
    && __SIZEOF_INT__ < __SIZEOF_LONG_LONG__
static_assert (__is_same (__make_unsigned (const E1), const unsigned int), "");
static_assert (__is_same (__make_unsigned (volatile E2), volatile unsigned char), "");
static_assert (__is_same (__make_unsigned (E3), unsigned short), "");
#if __SIZEOF_LONG__ < __SIZEOF_LONG_LONG__
static_assert (__is_same (__make_unsigned (const volatile E4), const volatile unsigned long long), "");
#else
static_assert (__is_same (__make_unsigned (const volatile E4), const volatile long unsigned), "");
#endif
#if defined(__SIZEOF_INT128__) && __SIZEOF_LONG_LONG__ < __SIZEOF_INT128__
static_assert (__is_same (__make_unsigned (const E5), const U128), "");
#endif
#if __cpp_char8_t >= 202207L
static_assert (__is_same (__make_unsigned (volatile char8_t), volatile unsigned char), "");
#endif
static_assert (sizeof (char16_t) != sizeof (short) || __is_same (__make_unsigned (char16_t), unsigned short), "");
static_assert (sizeof (char32_t) != sizeof (int) || __is_same (__make_unsigned (const volatile char32_t), const volatile unsigned), "");
static_assert (sizeof (wchar_t) != sizeof (short) || __is_same (__make_unsigned (wchar_t), unsigned short), "");
static_assert (sizeof (wchar_t) != sizeof (int) || __is_same (__make_unsigned (wchar_t), unsigned int), "");
#endif
using T4 = unsigned;
static_assert (__is_same (__make_unsigned (T4), unsigned), "");
