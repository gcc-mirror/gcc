// { dg-do compile { target c++26 } }

template<typename> concept conc = requires { true; };
constexpr auto r = ^^conc;
constexpr auto x = ^^conc<int>;  // { dg-error "cannot be applied to a concept check" }
