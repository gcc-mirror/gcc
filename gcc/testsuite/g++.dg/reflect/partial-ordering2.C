// PR c++/129115
// { dg-do compile { target c++26 } }
// { dg-additional-options "-freflection" }

template <auto R, class T>
void f(typename [: R :]<T>) {}

template <class T> struct A { };
constexpr auto AR = ^^A;

int main()
{
   A<int> a;
   f<AR>(a);
   f(a);      // { dg-error "no matching" }
}
