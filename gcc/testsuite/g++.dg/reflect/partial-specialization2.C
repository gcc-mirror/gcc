// PR c++/129115
// { dg-do compile { target c++26 } }
// { dg-additional-options "-freflection" }

template<typename> struct X {};

template<auto R>
struct Outer {
  template<typename> struct In { static constexpr int value = 0; };
  template<typename T> struct In<typename [: R :]<T>> { static constexpr int value = 1; };
};
static_assert (Outer<^^X>::In<X<int>>::value == 1);
static_assert (Outer<^^X>::In<int>::value == 0);

template<auto> struct N {};
template<auto R> struct N<([: R :])> {};    // { dg-error "not deducible" }

template<auto> int w = 0;
template<auto R> int w<([: R :])> = 1;	    // { dg-error "not deducible" }

template<typename>
struct O {
  template<auto> struct N {};
  template<auto R> struct N<([: R :])> {};  // { dg-error "not deducible" }
  template<auto> static constexpr int w = 0;
  template<auto R> static constexpr int w<([: R :])> = 1; // { dg-error "not deducible" }
};
