// PR c++/129115
// { dg-do compile { target c++26 } }
// { dg-additional-options "-freflection" }

template<typename T> struct M { typename [: ^^T :] get (typename [: ^^T :] x); };
template<typename T> typename [: ^^T :] M<T>::get (typename [: ^^T :] x) { return x; }
int m = M<int>{}.get (3);
