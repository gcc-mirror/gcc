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

template <int N>
constexpr int foo (_BitInt (N)) { return N; }
template <size_t N>
constexpr int bar (unsigned _BitInt (N)) { return N; }
template <size_t N>
constexpr int baz (_BitInt (N)) { return -int (N); }
template <size_t N>
constexpr int baz (unsigned _BitInt (N)) { return N; }
#if __cplusplus >= 201703L
template <typename T, T N>
constexpr T qux (_BitInt (N)) { return N; }
#endif
#if __cpp_concepts >= 202002L
template <typename T>
static constexpr bool is_bitintc_v = requires { baz (T ()); };
#endif

static_assert (foo (0wb) == 1, "");
static_assert (foo (1wb) == 2, "");
static_assert (foo (78262296091114787wb) == 58, "");
static_assert (bar (0uwb) == 1, "");
static_assert (bar (1uwb) == 1, "");
static_assert (bar (2uwb) == 2, "");
static_assert (bar (78262296091114787uwb) == 57, "");
static_assert (baz (0wb) == -1, "");
static_assert (baz (1wb) == -2, "");
static_assert (baz (78262296091114787wb) == -58, "");
static_assert (baz (0uwb) == 1, "");
static_assert (baz (1uwb) == 1, "");
static_assert (baz (2uwb) == 2, "");
static_assert (baz (78262296091114787uwb) == 57, "");
#if __cplusplus >= 201703L
static_assert (same_type <decltype (qux (0wb)), size_t>::value, "");
static_assert (qux (68796wb) == 18, "");
#endif
static_assert (foo <42> (0) == 42, "");
static_assert (bar <42> (0) == 42, "");
template <size_t N>
struct S { using T = unsigned _BitInt(N); };
static_assert (same_type <S <42>::T, unsigned _BitInt (42)>::value, "");
char *p;
static_assert (is_bitint <decltype (0wb)>::value, "");
static_assert (is_bitint <decltype (0uwb)>::value, "");
static_assert (is_bitint <decltype (78262296091114787wb)>::value, "");
static_assert (is_bitint <decltype (78262296091114787uwb)>::value, "");
static_assert (!is_bitint <decltype (0)>::value, "");
static_assert (is_bitint <_BitInt (5)>::value, "");
static_assert (is_bitint <_BitInt (5) unsigned>::value, "");
static_assert (is_bitint <_BitInt (__BITINT_MAXWIDTH__) signed>::value, "");
static_assert (is_bitint <unsigned _BitInt (__BITINT_MAXWIDTH__)>::value, "");
static_assert (!is_bitint <size_t>::value, "");
static_assert (!is_bitint <decltype (p - p)>::value, "");
static_assert (!is_bitint <char>::value, "");
static_assert (!is_bitint <signed char>::value, "");
static_assert (!is_bitint <unsigned char>::value, "");
static_assert (!is_bitint <short>::value, "");
static_assert (!is_bitint <unsigned short>::value, "");
static_assert (!is_bitint <int>::value, "");
static_assert (!is_bitint <unsigned int>::value, "");
static_assert (!is_bitint <long>::value, "");
static_assert (!is_bitint <unsigned long>::value, "");
static_assert (!is_bitint <long long>::value, "");
static_assert (!is_bitint <unsigned long long>::value, "");
static_assert (!is_bitint <float>::value, "");
static_assert (!is_bitint <double>::value, "");
static_assert (!is_bitint <long double>::value, "");
#if __cpp_concepts >= 202002L
static_assert (is_bitintc_v <decltype (0wb)>);
static_assert (is_bitintc_v <decltype (0uwb)>);
static_assert (is_bitintc_v <decltype (78262296091114787wb)>);
static_assert (is_bitintc_v <decltype (78262296091114787uwb)>);
static_assert (!is_bitintc_v <decltype (0)>);
static_assert (is_bitintc_v <_BitInt (5)>);
static_assert (is_bitintc_v <_BitInt (5) unsigned>);
static_assert (is_bitintc_v <_BitInt (__BITINT_MAXWIDTH__) signed>);
static_assert (is_bitintc_v <unsigned _BitInt (__BITINT_MAXWIDTH__)>);
static_assert (!is_bitintc_v <size_t>);
static_assert (!is_bitintc_v <decltype (p - p)>);
static_assert (!is_bitintc_v <char>);
static_assert (!is_bitintc_v <signed char>);
static_assert (!is_bitintc_v <unsigned char>);
static_assert (!is_bitintc_v <short>);
static_assert (!is_bitintc_v <unsigned short>);
static_assert (!is_bitintc_v <int>);
static_assert (!is_bitintc_v <unsigned int>);
static_assert (!is_bitintc_v <long>);
static_assert (!is_bitintc_v <unsigned long>);
static_assert (!is_bitintc_v <long long>);
static_assert (!is_bitintc_v <unsigned long long>);
static_assert (!is_bitintc_v <float>);
static_assert (!is_bitintc_v <double>);
static_assert (!is_bitintc_v <long double>);
#endif
