// PR c++/128540
// { dg-do compile { target c++26 } }
// { dg-additional-options "-freflection" }

template<auto N> int tv;
template<auto R> auto f () -> decltype(template [:R:]); // { dg-error "expected a reflection of a function template" }
// { dg-message "candidate 1: 'template<auto R> decltype \\(template \\\[: R :\\\]\\) f\\(\\)'" "" { target *-*-* } .-1 }

void
g ()
{
  f<^^tv>();  // { dg-error "no matching function for call" }
}
