// PR c++/129115
// { dg-do compile { target c++26 } }
// { dg-additional-options "-freflection" }

template<typename> struct S {};
template<typename T> struct S<typename [: ^^T :]> {};	    // { dg-error "not deducible" }
template<typename T> struct S<typename [: ^^T :]::type> {}; // { dg-error "not deducible" }

template<typename> int v = 0;
template<typename T> int v<typename [: ^^T :]> = 1;	    // { dg-error "not deducible" }

template<typename, typename> struct S2 {
  static constexpr int value = 0;
};
template<typename T> struct S2<T, typename [: ^^T :]> {
  static constexpr int value = 1;
};
static_assert (S2<int, int>::value == 1);
static_assert (S2<int, long>::value == 0);
